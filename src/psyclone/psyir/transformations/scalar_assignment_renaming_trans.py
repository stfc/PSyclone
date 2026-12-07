# -----------------------------------------------------------------------------
# BSD 3-Clause License
#
# Copyright (c) 2026, University of Cambridge, UK.
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are met:
#
# * Redistributions of source code must retain the above copyright notice, this
#   list of conditions and the following disclaimer.
#
# * Redistributions in binary form must reproduce the above copyright notice,
#   this list of conditions and the following disclaimer in the documentation
#   and/or other materials provided with the distribution.
#
# * Neither the name of the copyright holder nor the names of its
#   contributors may be used to endorse or promote products derived from
#   this software without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
# "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
# LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
# FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
# COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
# INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
# BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
# LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
# CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
# LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
# ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
# POSSIBILITY OF SUCH DAMAGE.
# -----------------------------------------------------------------------------
# Author: M. Naylor, University of Cambridge, UK
# -----------------------------------------------------------------------------

'''This module provides a transformation that gives each assignment to a
scalar integer or logical variable a unique target symbol. It uses the
:class:`psyclone.psyir.tools.scalar_assignment_tracker.ScalarAssignmentTracker`
to keep track of the current version of each variable while walking the
PSyIR. This is the PSyIR equivalent of the implicit versioning performed by
``ArrayIndexAnalysis`` when translating code to SMT.'''

from collections import defaultdict

from psyclone.core import Signature
from psyclone.psyGen import Transformation
from psyclone.psyir.nodes import (
    ArrayReference, Assignment, CodeBlock, IfBlock, Loop, Reference, Return,
    Routine, Schedule, StructureReference, WhileLoop)
from psyclone.psyir.symbols import DataSymbol
from psyclone.psyir.tools.scalar_assignment_tracker import (
    ScalarAssignmentTracker, ScalarKind, ScalarVersionFactory, scalar_kind)
from psyclone.psyir.transformations.transformation_error import (
    TransformationError)
from psyclone.utils import transformation_documentation_wrapper


class _PsyIRVersionFactory(ScalarVersionFactory):
    '''Factory that creates new PSyIR symbols for the versions of scalar
    variables tracked by :class:`ScalarAssignmentTracker`.

    :param routine: the routine in whose symbol table new symbols are
        created.
    '''

    def __init__(self, routine: Routine):
        self._routine = routine
        self._symbols = {}
        self._counters = defaultdict(int)

    def original(self, signature: Signature) -> DataSymbol:
        '''Return the original symbol for the given signature.

        :param signature: the variable of interest.
        :returns: the original DataSymbol.
        '''
        if signature not in self._symbols:
            self._symbols[signature] = self._routine.symbol_table.lookup(
                signature.var_name)
        return self._symbols[signature]

    def initial(self, signature: Signature, kind: ScalarKind):
        '''Return the original symbol as the initial version.'''
        return self.original(signature)

    def _new_symbol(self, signature: Signature) -> DataSymbol:
        '''Create a new symbol for a version of the given variable.'''
        original = self.original(signature)
        self._counters[signature] += 1
        return self._routine.symbol_table.new_symbol(
            root_name=f"{original.name}_v{self._counters[signature]}",
            symbol_type=DataSymbol,
            datatype=original.datatype)

    def on_assignment(self, signature: Signature, rhs_value,
                      kind: ScalarKind):
        '''Create a new symbol for an assignment.'''
        return self._new_symbol(signature)

    def on_kill(self, signature: Signature, kind: ScalarKind):
        '''Create a new symbol for an unknown value.'''
        return self._new_symbol(signature)


@transformation_documentation_wrapper
class ScalarAssignmentRenamingTrans(Transformation):
    '''This transformation gives each assignment to a scalar integer or
    logical variable a unique target symbol. References to the variable are
    updated to use the symbol corresponding to the current version.

    The transformation follows the same save/restore and "kill" rules as
    ``ArrayIndexAnalysis``. At control-flow joins and around loops it
    introduces explicit copy assignments so that the transformed code
    remains valid Fortran. It does not attempt to construct full SSA form.

    For example:

    .. code-block:: fortran

        subroutine sub(n)
          integer, intent(in) :: n
          integer :: i, tmp
          do i = 1, n
            tmp = i
            tmp = tmp + 1
            call use(tmp)
          end do
        end subroutine sub

    becomes something like:

    .. code-block:: fortran

        subroutine sub(n)
          integer, intent(in) :: n
          integer :: i
          integer :: tmp
          integer :: tmp_v1
          integer :: tmp_v2
          integer :: tmp_v3
          tmp_v1 = tmp
          do i = 1, n
            tmp_v2 = i
            tmp_v3 = tmp_v2 + 1
            call use(tmp_v3)
            tmp_v1 = tmp_v3
          end do
        end subroutine sub

    The exact names of the generated symbols depend on the names already
    present in the symbol table.
    '''

    def __str__(self):
        return ("Give each assignment to a scalar variable a unique target "
                "symbol.")

    def validate(self, node: Routine, options=None, **kwargs):
        '''Check that this transformation can be applied to the supplied
        node.

        :param node: the node to transform.
        :param options: a dictionary with options for transformations.
        :type options: Optional[Dict[str, Any]]

        :raises TransformationError: if the node is not a Routine or if it
            contains control flow that cannot be handled.
        '''
        if not options:
            self.validate_options(**kwargs)
        if not isinstance(node, Routine):
            raise TransformationError(
                f"Error in {self.name} transformation. This transformation "
                f"can only be applied to 'Routine' nodes, but found "
                f"'{type(node).__name__}'.")
        if node.walk(Return):
            raise TransformationError(
                f"Error in {self.name} transformation. Routines containing "
                f"'Return' statements are not supported.")
        if node.walk(CodeBlock):
            raise TransformationError(
                f"Error in {self.name} transformation. Routines containing "
                f"CodeBlocks are not supported.")
        super().validate(node, options=options, **kwargs)

    def apply(self, node: Routine, options=None, **kwargs):
        '''Apply the transformation to the supplied Routine.

        :param node: the routine to transform.
        :param options: a dictionary with options for transformations.
        :type options: Optional[Dict[str, Any]]
        '''
        self.validate(node, options=options, **kwargs)
        self._routine = node
        self._factory = _PsyIRVersionFactory(node)
        self._tracker = ScalarAssignmentTracker(self._factory)
        self._process(node)
        self._copy_back()

    def _replace_reads(self, node):
        '''Replace scalar references in the supplied node with the current
        version of the corresponding variable.

        :param node: the node whose references are to be updated.
        '''
        for ref in node.walk(Reference):
            if isinstance(ref, (ArrayReference, StructureReference)):
                continue
            sig, indices = ref.get_signature_and_indices()
            indices_flat = [index for inds in indices for index in inds]
            if indices_flat or len(sig) != 1:
                continue
            kind = scalar_kind(ref.datatype)
            if kind is None:
                continue
            current = self._tracker.current(sig, kind)
            if isinstance(current, DataSymbol) and ref.symbol is not current:
                ref.symbol = current

    def _written_scalars(self, node):
        '''Return the scalar variables written by the supplied node.

        :param node: the node to inspect.
        :returns: a list of (Signature, ScalarKind) pairs.
        '''
        result = []
        seen = set()
        var_accesses = node.reference_accesses()
        for sig, access_seq in var_accesses.items():
            if len(sig) != 1 or sig in seen:
                continue
            for access in access_seq.all_write_accesses:
                # Loop variables are handled by the Loop node itself.
                if isinstance(access.node, Loop):
                    continue
                if isinstance(access.node, Reference):
                    kind = scalar_kind(access.node.datatype)
                    if kind:
                        result.append((sig, kind))
                        seen.add(sig)
                        break
        return result

    @staticmethod
    def _insert_after(node, assignments):
        '''Insert the supplied assignments immediately after the given node.

        :param node: the node after which to insert.
        :param assignments: the assignments to insert.
        '''
        parent = node.parent
        position = node.position + 1
        for assignment in reversed(assignments):
            parent.children.insert(position, assignment)

    @staticmethod
    def _insert_before(node, assignments):
        '''Insert the supplied assignments immediately before the given node.

        :param node: the node before which to insert.
        :param assignments: the assignments to insert.
        '''
        parent = node.parent
        position = node.position
        for offset, assignment in enumerate(assignments):
            parent.children.insert(position + offset, assignment)

    def _kill_written_vars(self, node, written=None):
        '''Kill the scalar variables written by an unknown statement,
        preserving their runtime values with explicit copy assignments.

        :param node: the statement whose writes are to be killed.
        :param written: optional list of (Signature, ScalarKind) pairs that
            are written by the statement. If not supplied, it is computed
            from the statement.
        '''
        if written is None:
            written = self._written_scalars(node)
        copies = []
        for sig, kind in written:
            old_value = self._tracker.current(sig, kind)
            new_value = self._tracker.kill(sig, kind)
            copies.append(Assignment.create(Reference(new_value),
                                            Reference(old_value)))
        self._insert_after(node, copies)

    def _process_assignment(self, node: Assignment):
        '''Process an Assignment node.

        :param node: the assignment to process.
        '''
        if isinstance(node.lhs, Reference):
            sig, indices = node.lhs.get_signature_and_indices()
            indices_flat = [index for inds in indices for index in inds]
            if indices_flat == [] and len(sig) == 1:
                kind = scalar_kind(node.lhs.datatype)
                if kind:
                    self._replace_reads(node.rhs)
                    new_symbol = self._tracker.assign(sig, None, kind)
                    node.lhs.symbol = new_symbol
                    return
        # Unsupported assignment: still update reads and handle any scalar
        # writes in the statement conservatively.
        written = self._written_scalars(node)
        self._replace_reads(node)
        self._kill_written_vars(node, written)

    def _process_if(self, node: IfBlock):
        '''Process an IfBlock, inserting copies at the join point.

        :param node: the if-block to process.
        '''
        self._replace_reads(node.condition)
        branches = [node.if_body]
        if node.else_body is not None:
            branches.append(node.else_body)

        written = []
        seen = set()
        for branch in branches:
            for sig, kind in self._written_scalars(branch):
                if sig not in seen:
                    seen.add(sig)
                    written.append((sig, kind))

        incoming = {sig: self._tracker.current(sig, kind)
                    for sig, kind in written}

        branch_maps = []
        for branch in branches:
            self._tracker.save()
            self._process(branch)
            branch_maps.append(self._tracker.snapshot())
            self._tracker.restore()

        merge_info = []
        for sig, kind in written:
            finals = []
            for branch_map in branch_maps:
                if sig in branch_map:
                    finals.append(branch_map[sig][1])
                else:
                    finals.append(incoming[sig])
            if any(final is not incoming[sig] for final in finals):
                merge = self._factory.on_kill(sig, kind)
                merge_info.append((sig, kind, merge, finals))

        if merge_info and node.else_body is None:
            node.children.append(Schedule())
            branches.append(node.else_body)
            for (sig, _, _, finals) in merge_info:
                finals.append(incoming[sig])

        for sig, kind, merge, finals in merge_info:
            for branch, final in zip(branches, finals):
                branch.children.append(
                    Assignment.create(Reference(merge), Reference(final)))
            self._tracker.bind(sig, merge, kind)

    def _prepare_loop(self, node, loop_body):
        '''Insert copy-in assignments for the variables written in a loop
        body and bind them to fresh loop-carried symbols.

        :param node: the loop node.
        :param loop_body: the body of the loop.
        :returns: a pair containing the saved tracker state and a mapping
            from (Signature, ScalarKind) to loop-carried symbols.
        '''
        written = self._written_scalars(loop_body)
        saved_state = self._tracker.snapshot()
        loop_symbols = {}
        copies = []
        for sig, kind in written:
            incoming = self._tracker.current(sig, kind)
            loop_symbol = self._factory.on_kill(sig, kind)
            loop_symbols[(sig, kind)] = loop_symbol
            copies.append(Assignment.create(Reference(loop_symbol),
                                            Reference(incoming)))
            self._tracker.bind(sig, loop_symbol, kind)
        self._insert_before(node, copies)
        return saved_state, loop_symbols

    def _finish_loop(self, node, loop_body, saved_state, loop_symbols):
        '''Insert copy-out assignments at the end of a loop body and restore
        the tracker state after the loop.

        :param node: the loop node.
        :param loop_body: the body of the loop.
        :param saved_state: the tracker state saved before the loop.
        :param loop_symbols: mapping from written variables to their
            loop-carried symbols.
        '''
        copies = []
        for (sig, kind), loop_symbol in loop_symbols.items():
            final = self._tracker.current(sig, kind)
            copies.append(Assignment.create(Reference(loop_symbol),
                                            Reference(final)))
        loop_body.children.extend(copies)
        self._tracker.restore_snapshot(saved_state)
        for (sig, kind), loop_symbol in loop_symbols.items():
            self._tracker.bind(sig, loop_symbol, kind)

    def _process_loop(self, node: Loop):
        '''Process a Loop node.

        :param node: the loop to process.
        '''
        self._replace_reads(node.start_expr)
        self._replace_reads(node.stop_expr)
        self._replace_reads(node.step_expr)
        saved_state, loop_symbols = self._prepare_loop(node, node.loop_body)
        # The loop variable itself is not renamed; the Loop node updates it.
        loop_sig = Signature(node.variable.name)
        self._tracker.bind(loop_sig, node.variable, ScalarKind.INTEGER)
        self._process(node.loop_body)
        self._finish_loop(node, node.loop_body, saved_state, loop_symbols)
        self._tracker.bind(loop_sig, node.variable, ScalarKind.INTEGER)

    def _process_while(self, node: WhileLoop):
        '''Process a WhileLoop node.

        :param node: the loop to process.
        '''
        # Create the loop-carried symbols first so that references in the
        # condition can be updated to use them.
        saved_state, loop_symbols = self._prepare_loop(node, node.loop_body)
        self._replace_reads(node.condition)
        self._process(node.loop_body)
        self._finish_loop(node, node.loop_body, saved_state, loop_symbols)

    def _process(self, node):
        '''Recursively process the supplied node.

        :param node: the node to process.
        '''
        if isinstance(node, (Routine, Schedule)):
            for child in list(node.children):
                self._process(child)
            return
        if isinstance(node, Assignment):
            self._process_assignment(node)
            return
        if isinstance(node, IfBlock):
            self._process_if(node)
            return
        if isinstance(node, Loop):
            self._process_loop(node)
            return
        if isinstance(node, WhileLoop):
            self._process_while(node)
            return
        # Any other statement is treated as an unknown write. The written
        # variables must be identified before references are replaced.
        written = self._written_scalars(node)
        self._replace_reads(node)
        self._kill_written_vars(node, written)

    def _copy_back(self):
        '''Copy the current versions of externally visible variables back to
        their original symbols.'''
        for sig, (kind, value) in self._tracker.snapshot().items():
            if not isinstance(value, DataSymbol):
                continue
            try:
                original = self._factory.original(sig)
            except KeyError:
                continue
            if value is original:
                continue
            if (original.is_argument or original.is_import or
                    original.is_modulevar or
                    original is self._routine.return_symbol):
                self._routine.children.append(
                    Assignment.create(Reference(original), Reference(value)))


# For Sphinx AutoAPI documentation generation
__all__ = ['ScalarAssignmentRenamingTrans']
