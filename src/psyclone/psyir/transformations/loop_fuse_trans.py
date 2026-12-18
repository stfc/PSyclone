# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module provides the generic loop fusion class, which is the base
class for all API-specific loop fusion transformations.
'''
import warnings
from collections.abc import Iterable

from psyclone.core import SymbolicMaths
from psyclone.domain.common.psylayer import PSyLoop
from psyclone.psyir.nodes import Assignment, Loop, Reference, Routine
from psyclone.psyir.tools import DependencyTools
from psyclone.psyir.transformations.loop_trans import LoopTrans
from psyclone.psyir.transformations.transformation_error import (
    LazyString,
    TransformationError,
)
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class LoopFuseTrans(LoopTrans):
    ''' Provides a generic loop-fuse transformation to two Nodes in the
    PSyIR of a Schedule after performing validity checks for the supplied
    Nodes. Examples are given in the descriptions of any children classes.

    If loops have different named loop variables, when possible the loop
    variable of the second loop will be renamed to be the same as the first
    loop. This has the side effect that the second loop's variable will no
    longer have its value modified, with the expectation that that value
    isn't used anymore.

    Note that the validation of this transformation still has several
    shortcomings, especially for domain API loops. Use at your own risk.
    '''
    def __str__(self):
        return "Fuse two adjacent loops together"

    # pylint: disable=arguments-renamed
    def validate(self, nodes: Iterable[Loop], options=None,
                 **kwargs):
        ''' Performs various checks to ensure that it is valid to apply
        the LoopFuseTrans transformation to the supplied Nodes.

        :param nodes: the nodes to be fused.
        :param options: a dictionary with options for transformations.
        :type options: Optional[Dict[str, Any]]

        :raises TransformationError: if one or both of the Nodes is/are not
                                     a :py:class:`psyclone.psyir.nodes.Loop`.
        :raises TransformationError: if one or both Nodes are not fully-formed.
        :raises TransformationError: if the Nodes do not have the same parent.
        :raises TransformationError: if the Nodes are not next to each
                                     other in the tree.
        :raises TransformationError: if the two Loops do not have the same
                                     iteration space.
        :raises TransformationError: if the two Loops don't share the same
                                     iteration variable, but make use of the
                                     other loop's variable in their body.
        :raises TransformationError: if there are dependencies between the
                                     loops that prevent the loop fusion.
        '''
        # pylint: disable=too-many-locals, too-many-branches
        if options:
            # TODO #2668: Deprecate options dict.
            warnings.warn(self._deprecation_warning, DeprecationWarning, 2)
            ignore_dep_analysis = options.get("force", False)
        else:
            self.validate_options(**kwargs)
            ignore_dep_analysis = self.get_option("force", **kwargs)
        if not isinstance(nodes, Iterable) or len(nodes) != 2:
            raise TransformationError(
                f"{self.name} expected an Iterable of 2 input nodes but was "
                f"provided {nodes}."
            )
        node1 = nodes[0]
        node2 = nodes[1]
        # Check that the supplied Nodes are Loops
        super().validate(node1, options=options, **kwargs)
        super().validate(node2, options=options, **kwargs)

        # Check loop1 and loop2 have the same parent
        if not node1.sameParent(node2):
            raise TransformationError(
                f"Error in {self.name} transformation. Loops do not have "
                f"the same parent.")

        # Check node1 and node2 are next to each other
        if abs(node1.position-node2.position) != 1:
            raise TransformationError(
                f"Error in {self.name} transformation. Nodes are not siblings "
                f"who are next to each other.")

        # Check node1 comes before node2:
        if node2.position-node1.position != 1:
            raise TransformationError(
                f"Error in {self.name} transformation. The second loop does "
                f"not immediately follow the first loop.")

        # Check that the iteration space is the same
        if isinstance(node1, PSyLoop) and isinstance(node2, PSyLoop):
            # TODO 1731: For some PSyLoops the iteration space is encoded just
            # in the attributes and not reflected in the loop bounds.
            if node1.iteration_space != node2.iteration_space:
                raise TransformationError(
                    f"Error in {self.name} transformation. Loops do not have "
                    f"the same iteration space.")
        else:
            if not (SymbolicMaths.equal(node1.start_expr, node2.start_expr) and
                    SymbolicMaths.equal(node1.stop_expr, node2.stop_expr) and
                    SymbolicMaths.equal(node1.step_expr, node2.step_expr)):
                # TODO #2498: This transformation assumes that all domain loop
                # bodies have only POINTWISE accesses to fields and does not
                # perform any dependency analysis.
                # This is wrong and it will generate incorrect code for any
                # kernel with STENCIL access.
                raise TransformationError(LazyString(
                    lambda node1=node1, node2=node2:
                        f"Error in {self.name} transformation. Loops do not "
                        f"have the same iteration space:\n"
                        f"{node1.debug_string()}\n"
                        f"{node2.debug_string()}"))

        if not ignore_dep_analysis:
            dep_tools = DependencyTools()
            can_be_fused = dep_tools.can_loops_be_fused(node1, node2)

            if not can_be_fused:
                messages = dep_tools.get_all_messages()
                raise TransformationError(f"{self.name}. {messages[0]}")

    # -------------------------------------------------------------------------
    def apply(self, nodes: Iterable[Loop], options=None,
              force: bool = False, **kwargs) -> None:
        # pylint: disable=arguments-differ
        ''' Fuses two loops represented by `psyclone.psyir.nodes.Loop` objects
        after performing validity checks.

        If the two loops don't have the same loop variable, the second loop's
        variable (and references to it inside the loop) will be changed to be
        references to the first loop's variable before merging. This has the
        side effect that the second loop's variable will no longer have its
        value modified, with the expectation that that value isn't used after.

        :param nodes: the nodes to be fused.
        :param options: a dictionary with options for transformations.
        :param force: whether to force fusion of the target loop
            (i.e. ignore any dependence analysis). This only skips a limited
            number of the checks, and does not fully force merging.

        '''
        # Validity checks for the supplied nodes
        self.validate(nodes, options=options, force=force, **kwargs)

        node1 = nodes[0]
        node2 = nodes[1]
        # Remove node2 from the parent
        node2.detach()

        loop_var1 = node1.variable
        loop_var2 = node2.variable

        # If the loop variable isn't the same, we change all uses of the
        # second loop's variable to reference the first loop's variable.
        # This has the side effect that loop_var2 will no longer have the
        # same value after the loop, with the expectation that it isn't used.
        if loop_var1 != loop_var2:
            references = node2.loop_body.walk(Reference)
            for ref in references:
                if ref.symbol == loop_var2:
                    ref.symbol = loop_var1

        # Add loop contents of node2 to node1
        node1.loop_body.children.extend(node2.loop_body.pop_all_children())

        # We need to remove all leftover references because lfric is compiled
        # with '-Werror=unused-variable'. Since we have fused loops, we only
        # need to look at the symbols appearing in the loop control of the
        # second loop, as these are the ones that have been detached.
        routine = node1.ancestor(Routine)
        if not routine:
            return

        all_accesses = routine.reference_accesses()

        lb_accesses = node2.start_expr.reference_accesses()
        lb_accesses.update(node2.stop_expr.reference_accesses())
        lb_accesses.update(node2.step_expr.reference_accesses())

        for sig in lb_accesses:

            if sig in all_accesses and all_accesses.is_read(sig):
                # Signature is read somewhere so symbol cannot be removed.
                continue

            if sig.is_structure:
                # Bound is a structure access so it's easiest not to
                # attempt to remove the associated structure variable.
                continue

            # Remove it provided all other accesses are just assignments to it.
            assigns: list[Assignment] = []

            # Allow for case of 0 accesses to 'sig'
            for access in all_accesses.get(sig, []):
                assign = access.node.ancestor(Assignment)
                if not (assign and access.node is assign.lhs):
                    break
                assigns.append(assign)
            else:
                rsym = node1.scope.symbol_table.lookup(sig.var_name)
                if rsym.is_automatic:
                    for assign in assigns:
                        assign.detach()
                    symtab = rsym.find_symbol_table(node1)
                    # TODO #898: Implement symbol removal
                    # pylint: disable=protected-access
                    symtab._symbols.pop(rsym.name)
