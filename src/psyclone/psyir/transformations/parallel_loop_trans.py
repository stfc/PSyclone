# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module provides the ParallelLoopTrans transformation.'''

import abc
from collections.abc import Iterable
import warnings
import logging

from psyclone import psyGen
from psyclone.core import Signature
from psyclone.domain.common.psylayer import PSyLoop
from psyclone.psyir import nodes
from psyclone.psyir.nodes import (
        Call, Loop, Reference, Routine, Assignment, IfBlock,
        BinaryOperation, IntrinsicCall
)
from psyclone.psyir.nodes.data_sharing_attribute_mixin import (
    DataSharingAttributeMixin)
from psyclone.psyir.symbols import Symbol
from psyclone.psyir.tools import (
        DependencyTools, DTCode, ReductionInferenceTool, ArrayIndexAnalysis
)
from psyclone.psyir.transformations.loop_trans import LoopTrans
from psyclone.psyir.transformations.async_trans_mixin import \
    AsyncTransMixin
from psyclone.psyir.transformations.transformation_error import \
    TransformationError

from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class ParallelLoopTrans(LoopTrans, AsyncTransMixin, metaclass=abc.ABCMeta):
    '''
    Adds an abstract directive (it needs to be specified by sub-classing this
    transformation) to a loop indicating that it should be parallelised. It
    performs some data dependency checks to guarantee that the loop can be
    parallelised without changing the semantics of it.

    If the nowait option is supplied to the apply function, then PSyclone will
    attempt to add the relevant asynchronous option to the directive, if
    supported. If its not supported, or PSyclone's analysis suggests that it
    cannot be launched asynchronously, the transformation will occur as though
    the nowait option was not supplied. If the asynchronous option is added,
    PSyclone will also generate a corresponding barrier before the next
    dependent statement.

    '''
    # The types of node that must be excluded from the section of PSyIR
    # being transformed.
    excluded_node_types = (nodes.Return, psyGen.HaloExchange, nodes.CodeBlock,
                           nodes.UnknownDirective)

    @abc.abstractmethod
    def _directive(self, children, collapse=None):
        '''
        Returns the directive object to insert into the Schedule.
        Must be implemented by sub-class.

        :param children: list of nodes that will be children of this Directive.
        :type children: list of :py:class:`psyclone.psyir.nodes.Node`
        :param int collapse: the number of tightly-nested loops to which
            this directive applies or None.

        :returns: the new Directive node.
        :rtype: sub-class of :py:class:`psyclone.psyir.nodes.Directive`.
        '''

    @staticmethod
    def _attempt_privatisation(
        loop: Loop,
        symbol_name: str,
        force_private: Iterable[str] = (),
        output_set: set[Symbol] | None = None
    ):
        ''' Check and (if dry_run is False) perform symbol privatisation
        for the given symbol_name in the given node.

        :param loop: the loop that will be parallelised.
        :param symbol_name: the symbol that we want to privatise.
        :param force_private: list of symbols explicitly requested to
            be private.
        :param output_set: Optional set of symbols on which to add each symbol
            identified as needed to be private.

        :returns: whether the symbol_name can be privatised.
        :rtype: bool
        '''
        try:
            sym = loop.scope.symbol_table.lookup(symbol_name)
        except KeyError:
            # Structures are reported with the full expression:
            # "mystruct%myfield" by the DA var_name, we purposely avoid
            # privatising these
            return False

        # This symbol was explicitly requested to be private
        if symbol_name.lower() in [name.lower() for name in force_private]:
            if output_set is not None:
                output_set.add(sym)
            return True

        loop.compute_cached_abs_positions()

        # Get the last access
        refs_in_loop = filter(lambda x: x.symbol is sym, loop.walk(Reference))
        refs_in_loop = list(refs_in_loop)
        last_access = refs_in_loop[-1]
        # If it's an assignment the last access is the one in the lhs
        if last_access.ancestor(Assignment):
            lhs = last_access.ancestor(Assignment).lhs
            if isinstance(lhs, Reference) and lhs.symbol is sym:
                last_access = lhs
        # If the value of the symbol is used after the loop, it cannot be
        # private
        if last_access.escapes_scope(loop):
            return False

        # Also prevent cases when the first access in the loop is a read that
        # could come from the previous iteration
        while True:
            first_access = refs_in_loop[0]
            # If it's an assignment the first access is the one in the rhs
            if first_access.ancestor(Assignment):
                rhs = first_access.ancestor(Assignment).rhs
                refs = filter(lambda x: x.symbol is sym, rhs.walk(Reference))
                refs = list(refs)
                if refs:
                    first_access = refs[0]
            if first_access.is_read:
                return False
            # If it is inside a conditional, there may be more entry points for
            # this symbol, so we look for the next 'first_access'
            inside_conditional = first_access.ancestor(IfBlock, limit=loop)
            if inside_conditional:
                following = inside_conditional.following_node()
                if not following:
                    break
                # Skip al references in the condition that we already checked
                refs_in_loop = list(filter(
                    lambda x: x.abs_position > following.abs_position,
                    refs_in_loop
                ))
            if not inside_conditional or not refs_in_loop:
                break

        if output_set is not None:
            output_set.add(sym)

        return True

    def validate(self, node, options=None, **kwargs):
        '''
        Perform validation checks before applying the transformation

        :raises TypeError: if 'collapse' is not an int or a bool.
        :raises TypeError: if 'ignore_dependencies_for' is not a list of str.
        :raises TransformationError: if the given loop iterates over a
            colours (LFRic domain) iteration space.
        :raises TransformationError: if the given loops calls a procedure that
            is not guaranteed to be pure (and therefore could have dependencies
            beyond the specified by the arguments intent)
        :raises TransformationError: if the given loop is inside a pure routine
            as these do not allow parallel constructs.
        :raises TransformationError: if there is a data dependency that
            prevents the parallelisation of the loop and the provided
            options don't disregard them.

        '''
        # Check that the supplied node is a Loop and does not contain any
        # unsupported nodes.
        super().validate(node, options=options, **kwargs)
        # TODO 2668 - options dict is deprecated.
        if not options:
            self.validate_options(**kwargs)
            verbose = self.get_option("verbose", **kwargs)
            collapse = self.get_option("collapse", **kwargs)
            force = self.get_option("force", **kwargs)
            force_private = self.get_option("force_private", **kwargs)
            ignore_dependencies_for = self.get_option(
                    "ignore_dependencies_for", **kwargs
            )
            if ignore_dependencies_for is None:
                ignore_dependencies_for = []
            sequential = self.get_option("sequential", **kwargs)
            privatise_arrays = self.get_option("privatise_arrays", **kwargs)
            reduction_ops = self.get_option("reduction_ops", **kwargs)
            if reduction_ops is None:
                reduction_ops = []
            use_smt_array_anal = self.get_option(
              "use_smt_array_anal", **kwargs)
            smt_timeout_ms = self.get_option("smt_timeout_ms", **kwargs)
            smt_use_bv = self.get_option("smt_use_bv", **kwargs)
            smt_int_width = self.get_option("smt_int_width", **kwargs)
        else:
            verbose = options.get("verbose", False)
            collapse = options.get("collapse", False)
            force = options.get("force", False)
            force_private = options.get("force_private", ())
            ignore_dependencies_for = options.get(
                    "ignore_dependencies_for", []
            )
            sequential = options.get("sequential", False)
            privatise_arrays = options.get("privatise_arrays", False)
            reduction_ops = options.get("reduction_ops", [])
            use_smt_array_anal = options.get("use_smt_array_anal", False)
            smt_timeout_ms = options.get("smt_timeout_ms", 5000)
            smt_use_bv = options.get("smt_use_bv", True)
            smt_int_width = options.get("smt_int_width", 32)

        # Check type of reduction_ops (not handled by validate_options)
        if not isinstance(reduction_ops, list):
            raise TypeError(
                    f"reduction_ops for ParallelLoopTrans.apply() should be "
                    f"a list but found type {type(reduction_ops).__name__}")
        for op in reduction_ops:
            if not isinstance(op, (BinaryOperation.Operator,
                                   IntrinsicCall.Intrinsic)):
                raise TypeError(
                        f"Elements of reduction_ops for "
                        f"ParallelLoopTrans.apply() should have type "
                        f"BinaryOperation.Operator or IntrinsicCall.Intrinsic "
                        f"but found {type(op).__name__}")

        # This method produces a list of inferred reduction clauses
        self.inferred_reduction_clauses: list[tuple[BinaryOperation.Operator,
                                                    Reference]] = []

        # Check we are not a sequential loop
        if (not sequential and isinstance(node, PSyLoop) and
                node.loop_type == 'colours'):
            raise TransformationError(f"Error in {self.name} transformation. "
                                      f"The target loop is over colours and "
                                      f"must be computed serially.")

        # If 'collapse' is specified, check that it is an int and that the
        # loop nest has at least that number of loops in it
        if collapse:
            if not isinstance(collapse, (int, bool)):
                raise TypeError(
                    f"The 'collapse' argument must be an integer or a bool but"
                    f" got an object of type {type(collapse)}")

        if not isinstance(privatise_arrays, bool):
            raise TypeError(
                f"The 'privatise_arrays' option must be a bool "
                f"but got an object of type {type(privatise_arrays).__name__}")

        routine = node.ancestor(Routine)
        if routine is not None and routine.parent is not None:
            rsym = routine.symbol
            if rsym.is_pure or rsym.is_elemental:
                raise TransformationError(
                    f"Loops inside a pure (or elemental) routine cannot be"
                    f" parallelised, but attempted to parallelise loop "
                    f"inside '{routine.name}'"
                )

        # If it's sequential or we 'force' the transformation, the validations
        # below this point are skipped
        if sequential or force:
            return

        # Check that all calls inside the loop are pure, and therefore all its
        # dependencies given by the intent of its arguments
        not_pure = [call.routine.name for call in node.walk(Call)
                    if not call.is_pure]
        if not_pure:
            message = (
                f"Loop cannot be parallelised because psyclone cannot "
                f"guarantee that the accesses to {sorted(set(not_pure))} are "
                f"arrays or pure calls. If they are but the symbol is "
                f"imported, try adding the module name to RESOLVE_IMPORTS.")
            if verbose:
                node.append_preceding_comment(message)
            raise TransformationError(message)

        if ignore_dependencies_for:
            if (not isinstance(ignore_dependencies_for, Iterable) or
                    isinstance(ignore_dependencies_for, str) or not all(
                    isinstance(v, str) for v in ignore_dependencies_for)):
                raise TypeError(
                    f"The 'ignore_dependencies_for' option must be an Iterable"
                    f" object containing str representing the "
                    f"symbols to ignore, but got '{ignore_dependencies_for}'.")

        dep_tools = DependencyTools()

        signatures = [Signature(name) for name in ignore_dependencies_for]

        if not node.independent_iterations(
                       dep_tools=dep_tools,
                       test_all_variables=True,
                       signatures_to_ignore=signatures):
            # The DependencyTools also returns False for things that are
            # not an issue, so we ignore specific messages.
            errors = []
            num_depedency_errors = 0
            for message in dep_tools.get_all_messages():
                if message.code == DTCode.WARN_SCALAR_WRITTEN_ONCE:
                    continue
                if (privatise_arrays and
                        message.code == DTCode.ERROR_WRITE_WRITE_RACE):
                    for var_name in message.var_names:
                        if not self._attempt_privatisation(node, var_name,
                                                           force_private):
                            errors.append(
                                f"The write-write dependency in '{var_name}'"
                                f" cannot be solved by automatic array "
                                f"privatisation. Use 'force_private' option"
                                f" if *YOU* can guarantee that it is private.")
                    continue
                # See if the scalar in question allows parallelisation of
                # the loop using reduction clauses.
                red_msg = ""
                if (reduction_ops and
                        message.code == DTCode.WARN_SCALAR_REDUCTION):
                    if len(message.var_infos) == 1:
                        (sig, access_info) = message.var_infos[0]
                        red_tool = ReductionInferenceTool(reduction_ops)
                        clause = red_tool.attempt_reduction(sig, access_info)
                        if clause:
                            self.inferred_reduction_clauses.append(clause)
                            continue
                        red_msg = (
                            f"Failed to automatically generate reduction "
                            f"clause for '{sig}' - unsupported form of "
                            f"reduction")

                if message.code == DTCode.ERROR_DEPENDENCY:
                    num_depedency_errors = num_depedency_errors + 1
                errors.append(str(message))
                if red_msg:
                    errors.append(red_msg)

            # Use ArrayIndexAnalysis
            if use_smt_array_anal:
                # Are all the errors array dependency errors?
                if len(errors) > 0 and len(errors) == num_depedency_errors:
                    # Try using the ArrayIndexAnalysis to prove that the
                    # dependency errors are false
                    arr_anal = ArrayIndexAnalysis(
                                 smt_timeout_ms=smt_timeout_ms,
                                 use_bv=smt_use_bv,
                                 int_width=smt_int_width)
                    if arr_anal.is_loop_conflict_free(node):
                        errors = []

            if errors:
                error_lines = "\n".join(errors)
                messages = (f"Loop cannot be parallelised because:\n"
                            f"{error_lines}\n"
                            f"Consider using the \"ignore_dependencies_for\""
                            f" transformation option if this is a false "
                            f"dependency\nConsider using the \"array_"
                            f"privatisation\" transformation option if "
                            f"this is a write-write dependency")
                if verbose:
                    # This message can get quite long, we will skip it if an
                    # ancestor loop already has the exact same message
                    cursor = node.ancestor(Loop)
                    while cursor:
                        if messages in cursor.preceding_comment:
                            break
                        cursor = cursor.ancestor(Loop)
                    if not cursor:
                        node.append_preceding_comment(f"PSyclone: {messages}")
                raise TransformationError(messages)

    def apply(self, node, options=None, verbose: bool = False,
              collapse: int | bool = False, force: bool = False,
              ignore_dependencies_for: None | list[str] = None,
              privatise_arrays: bool = False, sequential: bool = False,
              nowait: bool = False,
              reduction_ops: list[BinaryOperation.Operator |
                                  IntrinsicCall.Intrinsic] | None = None,
              force_private: Iterable[str] = (),
              use_smt_array_anal: bool = False,
              smt_timeout_ms: int = 5000,
              smt_use_bv: bool = True,
              smt_int_width: int = 32,
              **kwargs):
        '''
        Apply the Loop transformation to the specified node in a
        Schedule. This node must be a Loop since this transformation
        corresponds to wrapping the generated code with directives,
        e.g. for OpenMP:

        .. code-block:: fortran

          !$OMP DO
          do ...
             ...
          end do
          !$OMP END DO

        At code-generation time (when lowering is called), this node must be
        within (i.e. a child of) a PARALLEL region.

        :param node: the supplied node to which we will apply the
                loop parallelisation transformation.
        :type node: :py:class:`psyclone.psyir.nodes.Node`
        :param options: a dictionary with options for transformations.
        :type options: Optional[Dict[str, Any]]
        :param bool|int collapse: if it's a bool and is False
            (default), it won't collapse. If it's a bool and is True, it will
            collapse as much as possible. If it's an integer, it will attempt
            to collapse until the specified number of loops (if they exist and
            are safe to collapse them). The options 'ignore_dependencies_for'
            and 'force' also affect the collapse applicability analysis.
        :param bool force: whether to force parallelisation of the
            target loop (i.e. ignore any dependence analysis).
        :param Iterable[str] force_private: specify a list of symbol names
            explicitly requested to be private.
        :param Iterable[str] ignore_dependencies_for: specify a list of symbol
            names to ignore for the dependence analysis checks.
        :param bool sequential: whether this is a sequential loop.
        :param bool verbose: whether to report the reasons the
            validate and collapse steps have failed.
        :param bool nowait: whether to add a nowait clause and a
            corresponding barrier (or equivalent) to enable asynchronous
            execution.
        :param bool privatise_arrays: whether to make the write after write
            dependency symbols declared as private.
        :param reduction_ops: if non-empty, attempt parallelisation
            of loops by inferring reduction clauses involving any of
            the reduction operators in the list.
        :param bool use_smt_array_anal: whether to use the SMT-based
            ArrayIndexAnalysis to discharge false dependency errors.
        :param bool smt_timeout_ms: SMT solver timeout in milliseconds.
        :param bool smt_use_bv: use bit vectors or arbitary precision integers
            in the SMT solver?
        :param bool smt_int_width: width of Fortran integers in bits for
            the SMT solver.

        '''
        if not options:
            self.validate_options(
                    verbose=verbose, collapse=collapse, force=force,
                    ignore_dependencies_for=ignore_dependencies_for,
                    privatise_arrays=privatise_arrays,
                    sequential=sequential, nowait=nowait,
                    reduction_ops=reduction_ops, force_private=force_private,
                    use_smt_array_anal=use_smt_array_anal,
                    smt_timeout_ms=smt_timeout_ms,
                    smt_use_bv=smt_use_bv,
                    smt_int_width=smt_int_width,
                    **kwargs
            )
            # Rename the input options that are renamed in this apply method.
            # TODO 2668, rename options to be consistent.
            ignore_dep_analysis = force
            if ignore_dependencies_for is None:
                list_of_names = []
            else:
                list_of_names = ignore_dependencies_for
            if reduction_ops is None:
                reduction_ops = []
        else:
            # TODO 2668 - options dict is deprecated.
            warnings.warn(self._deprecation_warning, DeprecationWarning, 2)
            verbose = options.get("verbose", False)
            collapse = options.get("collapse", False)
            ignore_dep_analysis = options.get("force", False)
            list_of_names = options.get("ignore_dependencies_for", [])
            privatise_arrays = options.get("privatise_arrays", False)
            nowait = options.get("nowait", False)
            reduction_ops = options.get("reduction_ops", [])
            force_private = options.get("force_private", ())
            use_smt_array_anal = options.get("use_smt_array_anal", False)
            smt_timeout_ms = options.get("smt_timeout_ms", 5000)
            smt_timeout_ms = options.get("smt_use_bv", True)
            smt_int_width = options.get("smt_int_width", 32)

        self.validate(node, options=options, verbose=verbose,
                      collapse=collapse, force=force,
                      force_private=force_private,
                      ignore_dependencies_for=ignore_dependencies_for,
                      privatise_arrays=privatise_arrays,
                      sequential=sequential, nowait=nowait,
                      reduction_ops=reduction_ops,
                      use_smt_array_anal=use_smt_array_anal,
                      smt_timeout_ms=smt_timeout_ms,
                      smt_use_bv=smt_use_bv,
                      smt_int_width=smt_int_width,
                      **kwargs)

        logger = logging.getLogger(__name__)
        explicitly_private_symbols = set()
        for symbol_name in force_private:
            try:
                sym = node.scope.symbol_table.lookup(symbol_name)
                explicitly_private_symbols.add(sym)
            except KeyError:
                # This is not an error, but we will log the missed string
                logger.warning(
                    "%s has been provided with the '%s' symbol name in "
                    "the 'force_private' option, but there is no such "
                    "symbol in this scope.", self.name, symbol_name)

        list_of_signatures = [Signature(name) for name in list_of_names]
        dtools = DependencyTools()

        # Add all reduction variables inferred by 'validate' to the list
        # of signatures to ignore
        if self.inferred_reduction_clauses:
            for (_, ref) in self.inferred_reduction_clauses:
                sig = ref.get_signature_and_indices()[0]
                list_of_signatures.append(sig)

        # keep a reference to the node's original parent and its index as these
        # are required and will change when we change the node's location
        node_parent = node.parent
        node_position = node.position

        # If 'privatise_arrays' is specified, make the write-write symbols
        # private (we know this succeeds because the validate did a dry_run)
        if privatise_arrays and not node.independent_iterations(
                                   dep_tools=dtools,
                                   test_all_variables=True,
                                   signatures_to_ignore=list_of_signatures):
            for message in dtools.get_all_messages():
                if message.code == DTCode.ERROR_WRITE_WRITE_RACE:
                    for var_name in message.var_names:
                        self._attempt_privatisation(
                            node, var_name, force_private,
                            explicitly_private_symbols)

        # If 'collapse' is specified, check that it is an int and that the
        # loop nest has at least that number of loops in it
        if collapse:
            # Count the number of perfectly nested loops that can be collapsed
            num_collapsible_loops = 0
            next_loop = node
            previous_iteration_variables = []
            while isinstance(next_loop, Loop):
                previous_iteration_variables.append(next_loop.variable)
                num_collapsible_loops += 1
                if not isinstance(collapse, bool):
                    if num_collapsible_loops >= collapse:
                        break

                # If it has more than one child, the next loop will not be
                # perfectly nested, so stop searching. If there is no child,
                # we have an empty loop and we also stop here.
                if len(next_loop.loop_body.children) != 1:
                    if (next_loop.loop_body.children and
                            isinstance(next_loop.loop_body[0], Loop)):
                        next_loop.loop_body[0].append_preceding_comment(
                            "Loop cannot be collapsed because it has siblings")
                    break

                next_loop = next_loop.loop_body[0]
                if not isinstance(next_loop, Loop):
                    break

                # If it is a loop dependent on a previous iteration variable
                # (e.g. a triangular iteration space), it can not be collapsed
                dependent_on_previous_variable = False
                for bound in (next_loop.start_expr, next_loop.stop_expr,
                              next_loop.step_expr):
                    for ref in bound.walk(Reference):
                        if ref.symbol in previous_iteration_variables:
                            dependent_on_previous_variable = ref.symbol
                            break
                if dependent_on_previous_variable:
                    if verbose:
                        next_loop.append_preceding_comment(
                            f"Loop cannot be collapsed because one of the "
                            f"bounds depends on the previous iteration variab"
                            f"le '{dependent_on_previous_variable.name}'")
                    break

                # Check that the next loop has no loop-carried dependencies
                if not ignore_dep_analysis:
                    if not next_loop.independent_iterations(
                               dep_tools=dtools,
                               signatures_to_ignore=list_of_signatures):
                        msgs = dtools.get_all_messages()
                        # This warning message is not a problem
                        if all(msg.code == DTCode.WARN_SCALAR_WRITTEN_ONCE
                               for msg in msgs):
                            continue
                        discharge_errors = False

                        if use_smt_array_anal:
                            all_dep_errors = all(
                                msg.code == DTCode.ERROR_DEPENDENCY
                                for msg in msgs)
                            arr_anal = ArrayIndexAnalysis(
                                smt_timeout_ms=smt_timeout_ms,
                                use_bv=smt_use_bv,
                                int_width=smt_int_width)
                            discharge_errors = (
                                all_dep_errors and
                                arr_anal.is_loop_conflict_free(next_loop))

                        if not discharge_errors:
                            if verbose:
                                next_loop.preceding_comment = (
                                    "\n".join([str(m) for m in msgs]) +
                                    " Consider using the \"ignore_dependenc"
                                    "ies_for\" transformation option if this "
                                    "is a false dependency.")
                            break
        else:
            num_collapsible_loops = None

        # Add our orphan loop directive setting its parent to the node's
        # parent and its children to the node. This calls down to the sub-class
        # to get the type of directive we require.
        directive = self._directive([node.detach()], num_collapsible_loops)
        if isinstance(directive, DataSharingAttributeMixin):
            directive.explicitly_private_symbols.update(
                explicitly_private_symbols)

        # Add the loop directive as a child of the node's parent
        node_parent.addchild(directive, index=node_position)

        if nowait:
            self._add_asynchronicity(directive)


# For AutoAPI documentation generation.
__all__ = ["ParallelLoopTrans"]
