# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2024-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------
"""This module contains the DefinitionUseChain class"""

import sys
from typing import Iterable

from psyclone.core import Signature
from psyclone.errors import InternalError
from psyclone.psyir.nodes import (
    Assignment,
    Call,
    CodeBlock,
    IfBlock,
    IntrinsicCall,
    Loop,
    Node,
    Reference,
    RegionDirective,
    Return,
    Routine,
    Schedule,
    Statement,
    WhileLoop,
    PSyDataNode,
)
from psyclone.psyir.symbols import UnsupportedType, UnresolvedType


class DefinitionUseChain:
    """The DefinitionUseChain class is used to find nodes in a tree
    that have data dependencies on the provided reference.

    :param references: The References for which the dependencies will be
                       computed.
    :param control_flow_region: Optional region to search for data
                                dependencies. Default is the parent Routine or
                                the root of the tree's children if no ancestor
                                Routine exists.
    :param start_point: Optional argument to define a start point for the
                            dependency search.
    :param stop_point: Optional argument to define a stop point for the
                           dependency search.

    :raises TypeError: If one of the arguments is the wrong type.
    :raises InternalError: If not all of the references have the same parent.
    """

    def __init__(
        self,
        references: list[Reference] | Reference,
        control_flow_region: Iterable[Node] = (),
        start_point: int | None = None,
        stop_point: int | None = None,
    ):
        if isinstance(references, Reference):
            references = [references]
        if not isinstance(references, list):
            raise TypeError(
                f"The 'references' argument passed into a DefinitionUseChain "
                f"must be a list of References or a single Reference but "
                f"found '{type(references).__name__}'."
            )
        for ref in references:
            if not isinstance(ref, Reference):
                raise TypeError(
                    f"The 'references' argument passed into a "
                    f"DefinitionUseChain must be a Reference or "
                    f"list of References but found "
                    f"'{type(ref).__name__}'."
                )

        # These are maps of signatures to node for the region of code provided
        # to the DUC, for every signature:
        # - The uses collects every possible read reached from the start of the
        # region (until we find any guaranteed write).
        self._uses = {}
        # - The defout collects the nodes that could represent end points of
        # the signature use chain (all writes before the guaranteed write).
        self._defsout = {}
        # - The killed is a working collection used by compute_x_uses to store
        # writes found that are defenitely not the final write.
        self._killed = {}
        # - The reaches collects all nodes that can be reached for each
        # signature from the start of the region.
        self._reaches = {}

        # If there are no references we skip the remainder of the setup, as
        # we should not crash.
        if len(references) == 0:
            self._references = references
            self._scope = []
            return
        # We need all the references to have the same ancestor Schedule and
        # belong to the same child of the Schedule.
        # Skip this check if we only have 1 input.
        if len(references) > 1:
            parent = references[0].ancestor(Schedule)
            # Skip this check for detached nodes, since we get copies
            # provided to the recursive calls.
            if parent:
                parent_idx = references[0].path_from(parent)[0]
                for ref in references:
                    if (ref.ancestor(Schedule) is not parent or
                            ref.path_from(parent)[0] != parent_idx):
                        raise InternalError(
                            "All references provided into a "
                            "DefinitionUseChain must have the same parent in "
                            "the ancestor Schedule."
                            )
        # Make a shallow copy of the list so we can modify it.
        self._references = references[:]
        # Store the absolute positions and signatures for later.
        self._reference_signatures = []
        self._references_abs_pos = {}
        self._references[0].compute_cached_abs_positions()
        for ref in references:
            sig, _ = ref.get_signature_and_indices()
            self._reference_signatures.append(sig)
            self._references_abs_pos[sig] = ref.abs_position

        # To enable loops to work correctly we can set the start/stop point
        # and not just use base it on the reference's absolute position
        if start_point and not isinstance(start_point, int):
            raise TypeError(
                f"The start_point passed into a "
                f"DefinitionUseChain must be an int but found "
                f"'{type(start_point).__name__}'."
            )
        if stop_point and not isinstance(stop_point, int):
            raise TypeError(
                f"The stop_point passed into a "
                f"DefinitionUseChain must be an int but found "
                f"'{type(stop_point).__name__}'."
            )
        self._start_point = start_point
        self._stop_point = stop_point
        if not control_flow_region:
            self._scope = [references[0].ancestor(Routine)]
            if self._scope[0] is None:
                self._scope = references[0].root.children[:]
        else:
            # We need a list of regions for control flow.
            if not isinstance(control_flow_region, list):
                raise TypeError(
                    f"The control_flow_region passed into a "
                    f"DefinitionUseChain must be a list but found "
                    f"'{type(control_flow_region).__name__}'."
                )
            if not all(isinstance(x, Node) for x in control_flow_region):
                raise TypeError(
                    f"Each element of the control_flow_region passed into a "
                    f"DefinitionUseChain must be a Node but found a non-Node "
                    f"element. Full input is '{str(control_flow_region)}'."
                )
            self._scope = control_flow_region[:]

        # Initialise the maps with empty lists for each Signature.
        for sig in self._reference_signatures:
            self._uses[sig] = []
            self._defsout[sig] = []
            self._killed[sig] = []
            self._reaches[sig] = []

    @staticmethod
    def _find_matching_signature(sig: Signature,
                                  ref_sigs: list[Signature]) -> Signature | None:
        """
        :param sig: The signature to check for matches.
        :param ref_sigs: A list of signatures that sig is compared against.

        :returns: whether sig could match any of the signatures in the
            ref_sigs list. This also matches when either sig or a member of
            the ref_sigs list are structure accesses.
        """
        # Loop over the ref_sigs
        for sig2 in ref_sigs:
            # If the signature is the same then it matches.
            if sig == sig2:
                return sig2
            # If neither are structures we can proceed to the next.
            if not (sig.is_structure or sig2.is_structure):
                continue
            # Otherwise we need to check if the substructure matches.
            # We find the minimum length of the two signatures and check
            # for equality on that length.
            min_length = min(len(sig), len(sig2))
            if sig[0:min_length] == sig2[0:min_length]:
                return sig2
        return None

    @property
    def uses(self) -> dict[list[Node]]:
        """
        :returns: a map holding, for each referenced Symbol, the list of nodes
                  that use the value that the Symbol had before it is
                  reassigned.
        """
        return self._uses

    @property
    def defsout(self) -> dict[list[Node]]:
        """
        :returns: a map holding, for each referenced Symbol, the list of nodes
                  whose values reach the end of the block without being killed,
                  and therefore can have dependencies outside of this block.
        """
        return self._defsout

    @property
    def killed(self) -> dict[list[Node]]:
        """
        :returns: a map holding, for each reference Symbol, the list of nodes
                  that represent the last use of the assigned Symbol. Calling
                  next_access on any of these nodes will find a write that
                  reassigns the value of the Symbol inside this block.
        """
        return self._killed

    @property
    def is_basic_block(self) -> bool:
        """
        :returns: whether the scope of this DefinitionUseChain is a basic
                  block, i.e. whether it contains any control flow nodes.
        """
        # A basic block is a scope without any control flow nodes inside.
        # In PSyclone, possible control flow nodes are IfBlock, Loop
        # and WhileLoop, along with RegionDirectives.
        for node in self._scope:
            if node.has_descendant(
                    (IfBlock, Loop, WhileLoop, RegionDirective)):
                return False
        return True

    def find_forward_accesses(self) -> dict[Signature, list[Node]]:
        """
        Find all the forward accesses for the references defined in this
        DefinitionUseChain.
        Forward accesses are all of the References or Calls that read
        or write to the symbol of the reference up to the point that a
        write to the symbol is guaranteed to occur.
        PSyclone assumes all control flow may not be taken, so writes
        that occur inside control flow do not end the forward access
        chain.

        :returns: the forward accesses of the references given to this
                  DefinitionUseChain
        """
        if len(self._references) == 0:
            return {}
        # Compute the abs position caches as we'll use these a lot.
        # The compute_cached_abs_position will only do this if needed
        # so we don't need to check here.
        self._references[0].compute_cached_abs_positions()

        # Setup the start and stop positions
        save_start_position = self._start_point
        save_stop_position = self._stop_point
        # If there is no set start point, then we look for all
        # accesses after the Reference.
        if self._start_point is None:
            # If the references are children of a Call, then we can start
            # from after the Call as the Fortran rules guarantee no aliasing
            # in Call arguments.
            ancestor_call = self._references[0].ancestor(Call)
            if self._references[0].ancestor(Call) is not None:
                self._start_point = (
                    ancestor_call.get_last_descendant_node().abs_position
                )
            else:
                # Find the highest abs position, as all of these are contained
                # in the same parent. We start after the last of the provided
                # references, as for a statement such as b = a + a we don't
                # want to return any of the References to a if the second a
                # Reference is provided as an input to the DUC.
                self._start_point = max(
                    list(self._references_abs_pos.values())
                )
        # If there is no set stop point, then any Reference after
        # the start point can potentially be a forward access.
        if self._stop_point is None:
            self._stop_point = sys.maxsize
        if not self.is_basic_block:
            # If this isn't a basic block, then we find all of the basic
            # blocks.
            control_flow_nodes, basic_blocks = self._find_basic_blocks(
                self._scope
            )
            chains = []
            # Remove any empty blocks.
            base_len = len(basic_blocks)
            for i, block in enumerate(basic_blocks[::-1]):
                # If we have a basic block with no children then remove it,
                # e.g. for an if block with no code before the else
                # statement.
                if len(block) == 0:
                    # We also need to remove the corresponding
                    # control_flow_node to keep the chains and
                    # control_flow_node arrays associated correctly.
                    del basic_blocks[base_len-i-1]
                    del control_flow_nodes[base_len-i-1]
            # If this is the top level access, we need to check if the
            # reference has an ancestor loop. If it does, we find the
            # highest ancestor Loop in the tree and add a
            # DefinitionUseChain block at the start to search for things
            # before the Reference that can also be looped back to.
            # We should probably have this be any top level time this is
            # called but thats hard to otherwise track.
            if (
                isinstance(self._scope[0], Routine)
                or self._scope[0] is self._references[0].root
            ):
                # Check if there is an ancestor Loop/WhileLoop.
                ancestor = self._references[0].ancestor((Loop, WhileLoop))
                while ancestor is not None:
                    # Create a basic block for the ancestor Loop.
                    body = ancestor.loop_body.children[:]
                    # Find the stop point - this needs to be the node after
                    # the ancestor statement.
                    sub_stop_point = (
                        self._references[0].ancestor(Statement)
                        .get_last_descendant_node().abs_position + 1
                    )
                    # If we have a basic block with no children then skip it,
                    # e.g. for an if block with no code before the else
                    # statement.
                    if len(body) > 0:
                        # We make a copy of the reference to have a detached
                        # node to avoid handling the special cases based on
                        # the parents of the reference.
                        chain = DefinitionUseChain(
                            [ref.copy() for ref in self._references],
                            body,
                            start_point=ancestor.abs_position,
                            stop_point=sub_stop_point,
                        )
                        control_flow_nodes.insert(0, ancestor)
                        chains.insert(0, chain)
                    # If it's a while loop, create a basic block for the while
                    # condition.
                    if isinstance(ancestor, WhileLoop):
                        control_flow_nodes.insert(0, None)
                        sub_stop_point = ancestor.loop_body.abs_position
                        chain = DefinitionUseChain(
                            [ref.copy() for ref in self._references],
                            [ancestor.condition],
                            start_point=ancestor.abs_position,
                            stop_point=sub_stop_point,
                        )
                        chains.insert(0, chain)
                    ancestor = ancestor.ancestor((Loop, WhileLoop))

                # Check if there is an ancestor Assignment.
                ancestor = self._references[0].ancestor(Assignment)
                if ancestor is not None:
                    # If the reference is the lhs then we can ignore the RHS.
                    # This can only be the case if we only have a single
                    # reference input.
                    if (ancestor.lhs is self._references[0]
                            and len(self._references) == 1):
                        # Find the last node in the assignment
                        last_node = ancestor.get_last_descendant_node()
                        # Modify the start_point to only include the node after
                        # this assignment.
                        self._start_point = last_node.abs_position
                    elif (all([ref is not ancestor.lhs for
                               ref in self._references])):
                        # Add the lhs as a potential basic block with
                        # different start and stop positions, but don't
                        # include the lhs if the lhs is present.
                        chain = DefinitionUseChain(
                            [ref.copy() for ref in self._references],
                            [ancestor.lhs],
                            start_point=ancestor.lhs.abs_position - 1,
                            stop_point=ancestor.lhs.abs_position + 1,
                        )
                        index = len(chains)
                        # This chain is missed by the call to
                        # _find_basic_blocks, so we nede to add a None
                        # into the control_flow_nodes list at the correct
                        # place to keep behaviour correct.
                        control_flow_nodes.insert(index, None)
                        chains.append(chain)
                        # N.B. For now this assumes that for an expression
                        # b = a * a, that next_access to the first Reference
                        # to a should not return the second Reference to a.
            # Now add all the other standardly handled basic_blocks to the
            # list of chains.
            for cfn, block in zip(control_flow_nodes[:], basic_blocks):
                chain = DefinitionUseChain(
                    self._references[:],
                    block,
                    start_point=self._start_point,
                    stop_point=self._stop_point,
                )
                chains.append(chain)
                control_flow_nodes.append(None)

            for i, chain in enumerate(chains):
                # Compute the defsout, killed and reaches for the block.
                chain.find_forward_accesses()
                cfn = control_flow_nodes[i]

                if cfn is None:
                    # We're outside a control flow region, updating the reaches
                    # here is to find all the reached nodes.
                    # Some signatures may already have been removed by being
                    # killed, so we only add those that haven't already been
                    # killed.
                    for sig in chain._reaches:
                        if sig in self._reference_signatures:
                            for ref in chain._reaches[sig]:
                                # Add unique references to reaches. We always
                                # need to check as the input can have multiple
                                # References to the same symbol.
                                for ref2 in self._reaches[sig]:
                                    if ref2 is ref:
                                        break
                                else:
                                    self._reaches[sig].append(ref)
                    # If we have a defsout in the chain then we can stop for
                    # that reference as we will never get past the write
                    # as it's not conditional. Since we don't always include
                    # the LHS of an assignment into the chain we skip the
                    # signature if it's not present in the chain defsout dict.
                    to_remove = []
                    for i, sig in enumerate(self._reference_signatures):
                        if (sig in chain.defsout and
                                len(chain.defsout[sig]) > 0):
                            # Make sure we propagate the defsout updates
                            # to ensure we don't go past it for other
                            # accesses above.
                            self._defsout[sig].extend(chain.defsout[sig])
                            to_remove.append(i)
                    for i in to_remove[::-1]:
                        self._references.pop(i)
                        self._reference_signatures.pop(i)
                    # If we have found an end point for all references then
                    # we can finish.
                    if len(self._references) == 0:
                        # Reset the start and stop points before returning
                        # the result.
                        self._start_point = save_start_position
                        self._stop_point = save_stop_position
                        return self._reaches
                else:
                    # We assume that the control flow here could be 'not
                    # taken', i.e. that this doesn't kill the chain.
                    # TODO #2760: In theory we could analyse loop structures
                    # or if block structures to see if we're guaranteed to
                    # write to the symbol.
                    for sig in chain._reaches:
                        # Not all signatures are still being searched for,
                        # some have already been killed by previous accesses
                        # so we should skip them.
                        if sig in self._reference_signatures:
                            for ref in chain._reaches[sig]:
                                # Add unique references to reaches. Since we
                                # could have multiple references to the same
                                # symbol in the input they're not unique, so
                                # we need to check for uniqueness. As nodes
                                # can be == but not the same object, this
                                # has to be done using a loop and `is`.
                                for ref2 in self._reaches[sig]:
                                    if ref2 is ref:
                                        break
                                else:
                                    self._reaches[sig].append(ref)
        else:
            # Check if there is an ancestor Assignment.
            ancestor = self._references[0].ancestor(Assignment)
            if ancestor is not None:
                # If any of the references is the lhs then we can ignore the
                # RHS.
                if any([ancestor.lhs is ref for ref in self._references]):
                    # Find the last node in the assignment
                    last_node = ancestor.get_last_descendant_node()
                    # Modify the start_point to only include the node after
                    # this assignment.
                    self._start_point = last_node.abs_position
                elif ancestor.lhs is self._scope[0] and len(self._scope) == 1:
                    # If the ancestor LHS is the scope of this chain then we
                    # do nothing.
                    pass
                else:
                    # Add the lhs as a potential basic block with different
                    # start and stop positions.
                    chain = DefinitionUseChain(
                        [ref for ref in self._references],
                        [ancestor.lhs],
                        start_point=ancestor.lhs.abs_position - 1,
                        stop_point=ancestor.lhs.abs_position + 1,
                    )
                    # Find any forward_accesses in the lhs.
                    chain.find_forward_accesses()
                    for sig in chain._reaches:
                        if sig in self._reference_signatures:
                            for ref in chain._reaches[sig]:
                                self._reaches[sig].append(ref)
                    # If we have a defsout in the chain then we can stop as we
                    # will never get past the write as it's not conditional.
                    to_remove = []
                    for i, sig in enumerate(self._reference_signatures):
                        if len(chain.defsout[sig]) > 0:
                            to_remove.append(i)
                    for i in to_remove[::-1]:
                        self._references.pop(i)
                        self._reference_signatures.pop(i)
                    # If we have found an end point for all references then
                    # we can finish.
                    if len(self._references) == 0:
                        # Reset the start and stop points before returning
                        # the result.
                        self._start_point = save_start_position
                        self._stop_point = save_stop_position
                        return self._reaches
            # We can compute the rest of the accesses
            self._compute_forward_uses(self._scope)
            for sig in self._reference_signatures:
                for ref in self._uses[sig]:
                    self._reaches[sig].append(ref)
                # If this block doesn't kill any accesses, then we add
                # the defsout into the reaches array.
                if len(self.killed[sig]) == 0:
                    for ref in self._defsout[sig]:
                        self._reaches[sig].append(ref)
                else:
                    # If this block killed any accesses, then the first element
                    # of the killed writes is the access that we're
                    # dependent with.
                    self._reaches[sig].append(self.killed[sig][0])

        # Reset the start and stop points before returning the result.
        self._start_point = save_start_position
        self._stop_point = save_stop_position
        return self._reaches

    def _check_forward_parent_codeblock(self, reference: Reference) -> None:
        """
        Updates the defsout and killed dicts when a Codeblock is found
        as a parent of a Reference during _compute_forward_uses.

        :param reference: The Reference contained in a CodeBlock.

        """
        for i, ref in enumerate(self._references[:]):
            if ref.symbol.is_automatic:
                continue  # We use the standard reference logic
            # If not, assume the worst for a CodeBlock and we count
            # them as killed and defsout and uses.
            sig = self._reference_signatures[i]
            if self._defsout[sig]:
                self._killed[sig].extend(self._defsout[sig])
                self._defsout[sig] = []
            self._defsout[sig].append(reference)

    def _check_forward_codeblock(self, reference: CodeBlock) -> bool:
        """
        Updates the defsout and killed dicts when a CodeBlock is
        found during _compute_forward_uses.

        :param reference: The CodeBlock being analysed.

        :returns: whether the calling function should terminate.

        :raises NotImplementedError: If a GOTO statement is found in the code
                                     region.
        """
        # CodeBlocks only find symbols, so we can only do as good
        # as checking the symbol - this means we can get false
        # positives for structure accesses inside CodeBlocks.
        if reference.contains_goto_stmt():
            raise NotImplementedError(
                "DefinitionUseChains can't handle code containing"
                " GOTO statements."
            )
        # If we find an Exit or Cycle statement, we can't
        # reach further in this code region so we can return.
        if (reference.contains_exit_stmt() or
                reference.contains_cycle_stmt()):
            return True

        for i, ref in enumerate(self._references[:]):
            # If the DUC's searched Reference is to an UnsupportedType then
            # it needs to assume the worst case for the CodeBlock if it
            # contains an UnsupportedType or UnresolvedType
            if isinstance(ref.datatype, UnsupportedType):
                for sym in reference.get_symbol_names():
                    symbol = reference.scope.symbol_table.lookup(
                        sym
                    )
                    if isinstance(symbol.datatype,
                                  (UnsupportedType,
                                   UnresolvedType)):
                        # Assume the worst for a CodeBlock and we count them
                        # as killed and defsout.
                        sig = self._reference_signatures[i]
                        if self._defsout[sig]:
                            self._killed[sig].extend(
                                self._defsout[sig]
                            )
                            self._defsout[sig] = []
                        self._defsout[sig].append(reference)
                continue
        return False

    def _check_forward_call(self, reference: Call) -> None:
        """
        Updates the defsout and killed dicts when a Call is
        found during _compute_forward_uses.

        :param reference: The Call being analysed.
        """
        # If it's a local variable we can ignore it as we'll catch
        # the Reference later if it's passed into the Call.
        for i, ref in enumerate(self._references[:]):
            if ref.symbol.is_automatic:
                continue
            if isinstance(reference, IntrinsicCall):
                # IntrinsicCall can only do stuff to arguments, these will be
                # caught by Reference walk already. Note that this assumes
                # two symbols are not aliases of each other.
                continue
            if reference.is_pure:
                # Pure subroutines only touch their arguments, so we'll catch
                # the arguments that are passed into the call later as
                # References.
                continue
            # For now just assume calls are bad if we have a non-local
            # variable: we treat them as though they were a write.
            sig = self._reference_signatures[i]
            if self._defsout[sig]:
                self._killed[sig].extend(self._defsout[sig])
                self._defsout[sig] = []
            self._defsout[sig].append(reference)

    def _check_forward_matched_reference(self, reference: Reference,
                                         matched_sig: Signature) -> None:
        """
        Updates the defsout, uses and killed dicts when a Reference
        is matched by name during _compute_forward_uses.

        :param reference: The Reference being analysed.
        :param matched_sig: The Signature that reference matches with.
        """
        # Work out if it's read only or not.
        assign = reference.ancestor(Assignment)
        if assign is not None:
            if reference.is_write:
                # This is a write to the reference, so kill the previous
                # defsout and set this to be the defsout.
                if self._defsout[matched_sig]:
                    self._killed[matched_sig].extend(self._defsout[matched_sig])
                    self._defsout[matched_sig] = []
                self._defsout[matched_sig].append(reference)
            elif (
                self._defsout[matched_sig]
                and assign.lhs is self._defsout[matched_sig][-1]
                and len(self._killed[matched_sig]) == 0
                and assign.lhs.get_signature_and_indices()[0] == matched_sig
                and any(
                    [assign.lhs is not ref for ref in self._references]
                )
            ):
                # reference is on the rhs of an assignment such as
                # a = a + 1. Since the PSyIR tree walk accesses
                # the lhs of an assignment before the rhs of an
                # assignment we need to not ignore these accesses.
                self._uses[matched_sig].append(reference)
            else:
                # Read only, so if we've not yet set written to this variable
                # this is a use.
                if not self._defsout[matched_sig]:
                    self._uses[matched_sig].append(reference)
        elif reference.is_write:
            # Otherwise we assume read/write access as PSyclone does not
            # know information about intents or CodeBlock accesses.
            if self._defsout[matched_sig]:
                self._killed[matched_sig].extend(self._defsout[matched_sig])
                self._defsout[matched_sig] = []
            self._defsout[matched_sig].append(reference)
        else:
            # Reference outside an Assignment - read only. This could be
            # References inside a While loop condition for example.
            if not self._defsout[matched_sig]:
                self._uses[matched_sig].append(reference)

    def _check_forward_unsupported_type(self, reference: Reference) -> None:
        """
        Updates the defsout and killed dicts when a Reference
        with an UnsupportedType datatype is matched
        during _compute_forward_uses.

        :param reference: The Reference being analysed.

        """
        # If it's accessed on the lhs of an assignment or as an
        # argument of a call then it's a write to every signature of
        # a Reference of an UnsupportedType, otherwise it's a read
        # to every signature of a Reference of an UnsupportedType.
        assign = reference.ancestor(Assignment)
        if assign is not None:
            if reference.is_write:
                for i, sig in enumerate(self._reference_signatures):
                    if not isinstance(
                        self._references[i].datatype,
                        UnsupportedType
                    ):
                        continue
                    if self._defsout[sig]:
                        self._killed[sig].extend(self._defsout[sig])
                        self._defsout[sig] = []
                    self._defsout[sig].append(reference)
            # If the reference is on the rhs of an assignment where the lhs
            # is a write to any of the signatures then this should be added
            # to the uses for that signature if it's also an UnsupportedType.
            elif (
                any((self._defsout[sig] and
                     self._defsout[sig][-1] is assign.lhs and
                     len(self._killed[sig]) == 0) for sig in
                    self._reference_signatures)
            ):
                for i, sig in enumerate(self._reference_signatures):
                    if not isinstance(
                        self._references[i].datatype,
                        UnsupportedType
                    ):
                        continue
                    if ((len(self._defsout[sig]) == 0 or
                        self._defsout[sig][-1] is assign.lhs) and
                            len(self._killed[sig]) == 0):
                        self._uses[sig].append(reference)
            else:
                # If the reference is on a rhs it is a use for any unkilled
                # unsupported type.
                for i, sig in enumerate(self._reference_signatures):
                    if not isinstance(
                        self._references[i].datatype,
                        UnsupportedType
                    ):
                        continue
                    if not self._defsout[sig]:
                        self._uses[sig].append(reference)

        elif reference.is_write:
            # If it's a write reference then it is considered a readwrite
            # to all UnsupportedType references.
            for i, sig in enumerate(self._reference_signatures):
                if not isinstance(self._references[i].datatype,
                                  UnsupportedType):
                    continue
                if self._defsout[sig]:
                    self._killed[sig].extend(self._defsout[sig])
                    self._defsout[sig] = []
                self._defsout[sig].append(reference)
        else:
            # Otherwise all other UnsupportedType References
            # count as a read to all UnsupportedType inputs.
            for i, sig in enumerate(self._reference_signatures):
                if not isinstance(self._references[i].datatype,
                                  UnsupportedType):
                    continue
                if not self._defsout[sig]:
                    self._uses[sig].append(reference)

    def _compute_forward_uses(self, basic_block_list: list[Node]) -> None:
        """
        Compute the forward uses for self._reference for the
        basic_block_list provided. This function will not work
        correctly if there is control flow inside the
        basic_block_list provided.
        Reads to the reference that occur before a write will
        be added to the self._uses array, the final write will
        be provided as self._defsout and all previous writes
        will be inside self._killed.

        :param basic_block_list: The list of nodes that make up the basic
                                 block to find the forward uses in.

        :raises NotImplementedError: If a GOTO statement is found in the code
                                     region.
        """
        # For a basic block we will only ever have one defsout per reference.
        self._defsout = {}
        for sig in self._reference_signatures:
            self._defsout[sig] = []
        for region in basic_block_list:
            for reference in region.walk((Reference, Call, CodeBlock, Return)):
                # Store the position instead of computing it twice.
                abs_pos = reference.abs_position
                if abs_pos <= self._start_point or abs_pos >= self._stop_point:
                    continue
                if isinstance(reference, Return):
                    # When we find a return statement any following statements
                    # can be ignored so we can return.
                    return
                # If its parent is an inquiry function then it's neither
                # a read nor write if it's the first argument.
                if (isinstance(reference.parent, IntrinsicCall) and
                        reference.parent.is_inquiry and
                        reference.parent.arguments[0] is reference):
                    continue
                if isinstance(reference.parent, CodeBlock):
                    self._check_forward_parent_codeblock(reference)
                if isinstance(reference, CodeBlock):
                    stop = self._check_forward_codeblock(reference)
                    if stop:
                        return
                elif isinstance(reference, Call):
                    self._check_forward_call(reference)
                # If we have a reference whose datatype is an
                # UnsupportedType then we must assume it is aliased and
                # therefore can access any other UnsupportedType Reference.
                elif isinstance(reference.datatype, UnsupportedType):
                    self._check_forward_unsupported_type(reference)
                elif DefinitionUseChain._find_matching_signature(
                        reference.get_signature_and_indices()[0],
                        self._reference_signatures
                ):
                    matched_sig = DefinitionUseChain._find_matching_signature(
                        reference.get_signature_and_indices()[0],
                        self._reference_signatures
                    )
                    self._check_forward_matched_reference(reference, matched_sig)

    def _find_basic_blocks(
        self, nodelist: list[Node]
    ) -> tuple[list[Node], list[list[Node]]]:
        """
        Compute the blocks inside the provided list of nodes.
        Each block is a set of nodes inside a control flow region, and
        may contain more control flow (which will be handled recursively
        later).
        Each block also has the control flow node stored that contains the
        block, e.g. for a Loop, the block consisting of loop.body will have
        contain the associated Loop at the same index in the control_flow_nodes
        return value.

        :param nodelist: The nodelist to compute the basic blocks from.

        :returns: (control_flow_nodes, basic_blocks). control_flow_nodes
                  contains the list of control_flow_nodes corresponding to
                  the lists of nodes contained in the basic_block list.
        """
        current_block = []
        # Keep track of the basic blocks.
        basic_blocks = []
        # Keep track of the control flow node that corresponds to a basic block
        # if one exists.
        control_flow_nodes = []
        # If we have the top level routine then the nodelist needs to be the
        # Routine's children.
        if len(nodelist) == 1 and isinstance(nodelist[0], Routine):
            nodelist = nodelist[0].children[:]
        # We expand Schedules if they're in the nodelist.
        new_nodelist = []
        for node in nodelist:
            if isinstance(node, Schedule):
                new_nodelist.extend(node.children[:])
            else:
                new_nodelist.append(node)
        nodelist = new_nodelist
        for node in nodelist:
            if isinstance(node, Loop):
                # Add any current block to the list of blocks.
                if len(current_block) > 0:
                    basic_blocks.append(current_block)
                    control_flow_nodes.append(None)
                    current_block = []
                # The start/stop/step expr are non-conditional (but
                # also read only).
                control_flow_nodes.append(None)
                current_block.append(node.start_expr)
                current_block.append(node.stop_expr)
                current_block.append(node.step_expr)
                # The variable_reference is written after the start/stop/step
                # are read, and is also non-conditional.
                current_block.append(node.variable_reference)
                basic_blocks.append(current_block)
                current_block = []
                # The loop body is a conditional.
                control_flow_nodes.append(node)
                basic_blocks.append(node.loop_body.children[:])
            elif isinstance(node, WhileLoop):
                if len(current_block) > 0:
                    basic_blocks.append(current_block)
                    control_flow_nodes.append(None)
                    current_block = []
                # The current block is a list of the parts of a Whileloop.
                # The while loop condition is non-conditional.
                control_flow_nodes.append(None)
                basic_blocks.append([node.condition])
                # the loop body is conditional.
                control_flow_nodes.append(node)
                basic_blocks.append(node.loop_body.children[:])
            elif isinstance(node, IfBlock):
                # Add any current block to the list of blocks.
                if len(current_block) > 0:
                    basic_blocks.append(current_block)
                    control_flow_nodes.append(None)
                    current_block = []
                # We add a basic block for each of the parts of an IfBlock.
                # No control for the condition - we always check that.
                control_flow_nodes.append(None)
                basic_blocks.append([node.condition])
                # If it is inside a loop, the condition can loop back to itself
                # or the other branch in the IfBlock
                if node.ancestor((Loop, WhileLoop)):
                    control_flow_nodes.append(node)
                    basic_blocks.append(node.if_body.children[:])
                    if node.else_body:
                        control_flow_nodes.append(node)
                        basic_blocks.append(node.else_body.children[:])
                    continue
                # Check if the node is in the else_body
                in_else_body = False
                if node.else_body:
                    refs = node.else_body.walk(Reference)
                    for ref in refs:
                        # If it's in the else_body we don't add the if_body
                        for ref2 in self._references:
                            if ref is ref2:
                                in_else_body = True
                                break
                        if in_else_body:
                            break
                if not in_else_body:
                    control_flow_nodes.append(node)
                    basic_blocks.append(node.if_body.children[:])
                # Check if the node is in the if_body
                in_if_body = False
                refs = node.if_body.walk(Reference)
                for ref in refs:
                    for ref2 in self._references:
                        if ref is ref2:
                            in_if_body = True
                            break
                    if in_if_body:
                        break
                if node.else_body and not in_if_body:
                    control_flow_nodes.append(node)
                    basic_blocks.append(node.else_body.children[:])
            elif isinstance(node, RegionDirective):
                # Add any current block to the list of blocks.
                if len(current_block) > 0:
                    basic_blocks.append(current_block)
                    control_flow_nodes.append(None)
                    current_block = []
                # TODO #2751 if directives are optional we should be more
                # careful, i.e. if we add support for the if clause.
                # We add a basic block for each of the parts of the
                # RegionDirective. We don't need to do anything with the
                # control flow storage.
                # This assumes that data in clauses is inquiry.
                control_flow_nodes.append(None)
                basic_blocks.append([node.dir_body])
            elif isinstance(node, PSyDataNode):
                # Add any current block to the list of blocks.
                if len(current_block) > 0:
                    basic_blocks.append(current_block)
                    control_flow_nodes.append(None)
                    current_block = []
                control_flow_nodes.append(None)
                basic_blocks.append([node.psy_data_body])
            else:
                # This is a basic node, add it to the current block
                current_block.append(node)
        if len(current_block) > 0:
            basic_blocks.append(current_block)
            control_flow_nodes.append(None)
        return control_flow_nodes, basic_blocks

    def _check_backward_codeblock(self, reference: CodeBlock) -> None:
        """
        Updates the defsout, uses, and killed dicts when a CodeBlock is
        found during _compute_backward_uses.

        :param reference: The CodeBlock being analysed.
        """
        for i, ref in enumerate(self._references[:]):
            # If the DUC's searched Reference is to an UnsupportedType then
            # it needs to assume the worst case for the CodeBlock if it
            # contains an UnsupportedType or UnresolvedType
            if isinstance(ref.datatype, UnsupportedType):
                for sym in reference.get_symbol_names():
                    symbol = reference.scope.symbol_table.lookup(sym)
                    if isinstance(symbol.datatype,
                                  (UnsupportedType,
                                   UnresolvedType)):
                        # Assume the worst for a CodeBlock and we count them
                        # as killed and defsout.
                        sig = self._reference_signatures[i]
                        if self._defsout[sig]:
                            self._killed[sig].extend(self._defsout[sig])
                            self._defsout[sig] = []
                        self._defsout[sig].append(reference)
                continue

    def _check_backward_call(self, reference: Call) -> None:
        """
        Updates the defsout, uses, and killed dicts when a Call is
        found during _compute_backward_uses.

        :param reference: The Call being analysed.
        """
        # If it's a local variable we can ignore it as we'll catch
        # the Reference later if it's passed into the Call.
        for i, ref in enumerate(self._references):
            if ref.symbol.is_automatic:
                continue
            # If the call is an ancestor of the Reference then we skip it
            # for backwards accesses.
            if ref.is_descendant_of(reference):
                continue
            if isinstance(reference, IntrinsicCall):
                # IntrinsicCall can only do stuff to arguments, these will
                # be caught by Reference walk already.
                continue
            if reference.is_pure:
                # Pure subroutines only touch their arguments, so we'll catch
                # the arguments that are passed into the call later as
                # References.
                continue
            # For now just assume calls are bad if we have a non-local variable
            # and we treat them as though they were a write.
            sig = self._reference_signatures[i]
            if self._defsout[sig]:
                self._killed[sig].extend(self._defsout[sig])
                self._defsout[sig] = []
            self._defsout[sig].append(reference)

    def _check_backward_matched_reference(self, reference: Reference,
                                          matched_sig: Signature) -> None:
        """
        Updates the defsout, uses, and killed dicts when a Reference matched
        by name is found during _compute_backward_uses.

        :param reference: The Reference being analysed.
        """
        # Work out if it's read only or not.
        assign = reference.ancestor(Assignment)
        # RHS reads occur "before" LHS writes, so if we hit the LHS or an
        # assignment then we won't have a dependency to the value used from
        # the LHS.
        if assign is not None:
            if reference.is_write:
                # Check if the RHS contains the self._references. Can't use
                # in since equality is not what we want here. We also only
                # stop if the stop_point of the chain is in the assignment's
                # rhs.
                # If the RHS contains the self._reference, then this LHS is
                # "after" so we skip it
                for ref in assign.rhs.walk(Reference):
                    if (
                        any([ref is ref2 for
                             ref2 in self._references])
                        and (self._stop_point == ref.abs_position
                             or (ref.ancestor(Call) and
                                 self._stop_point
                                 == ref.ancestor(Call).abs_position)
                            )
                    ):
                        return
                # This is a write to the reference, so kill the previous
                # defsout and set this to be the defsout.
                if self._defsout[matched_sig]:
                    self._killed[matched_sig].extend(self._defsout[matched_sig])
                    self._defsout[matched_sig] = []
                self._defsout[matched_sig].append(reference)
            elif (
                assign.lhs.get_signature_and_indices()[0] == matched_sig
                and any(
                    [assign.lhs is not ref for
                     ref in self._references]
                )
            ):
                # TODO #3552: This block is not well explained or understood
                # but is necessary to avoid incorrect results. An improved
                # implementation or comments explaining why will be added
                # later.
                # Reference is on the rhs of an assignment such as a = a + 1.
                # Since we're looping through the tree walk in reverse, we
                # find the a on the RHS of the statement separately from the
                # LHS when inside a loop and one of the self._references
                # appears in this RHS. In this case we avoid adding anything
                # from this RHS to the chain.
                return
            else:
                # Read only, so if we've not yet set written to this variable
                # this is a use.
                if not self._defsout[matched_sig]:
                    self._uses[matched_sig].append(reference)
        elif reference.is_write:
            # If we have a write then we mark it accordingly.
            if self._defsout[matched_sig]:
                self._killed[matched_sig].extend(self._defsout[matched_sig])
                self._defsout[matched_sig] = []
            self._defsout[matched_sig].append(reference)
        else:
            # Reference outside an Assignment - read only. This could be
            # References inside a While loop condition for example.
            if not self._defsout[matched_sig]:
                self._uses[matched_sig].append(reference)

    def _check_backward_unsupported_type(self, reference: Reference) -> None:
        """
        Updates the defsout and killed dicts when a Reference with an
        UnsupportedType datatype is matched during _compute_backward_uses.

        :param reference: The Reference being analysed.

        """
        assign = reference.ancestor(Assignment)
        if assign is not None:
            # If the reference is on the lhs of an Assignment it can only be
            # in the definition use chains of other UnsupportedTypes inputs
            # that are not on the right hand side of this assignment.
            if reference.is_write:
                for i, sig in enumerate(self._reference_signatures):
                    if not isinstance(
                        self._references[i].datatype, UnsupportedType
                    ):
                        continue
                    # If the input Reference is on the rhs of this
                    # assignment then we should skip the lhs.
                    if (any(self._references[i] is ref for
                            ref in assign.rhs.walk(Reference))):
                        continue
                    if self._defsout[sig]:
                        self._killed[sig].extend(self._defsout[sig])
                        self._defsout[sig] = []
                    self.defsout[sig].append(reference)
            else:
                # If the LHS of an Assignment is an UnsupportedType then we
                # can skip the RHS of this Assignment for UnsupportedTypes.
                # This handles cases such as a = a + 1, where searching
                # backwards from the a on the rhs needs to skip the lhs, as
                # semantically the access to the lhs happens after the access
                # to the rhs. This also applies for any pair of
                # UnsupportedType accesses, as the DUCs consider them to all
                # potentially access the same data.
                # TODO #3552: This block is not well explained or understood
                # but is necessary to avoid incorrect results. An improved
                # implementation or comments explaining why will be added
                # later.
                if isinstance(assign.lhs.datatype, UnsupportedType):
                    return
                # If it's on the RHS of an Assignment then we
                # add it as a read of all other UnsupportedTypes
                for i, sig in enumerate(self._reference_signatures):
                    if not isinstance(
                        self._references[i].datatype,
                        UnsupportedType
                    ):
                        continue
                    if not self._defsout[sig]:
                        self._uses[sig].append(reference)
        elif reference.is_write:
            # If it's a written Reference it is considered a readwrite
            # to all UnsupportedType references.
            for i, sig in enumerate(self._reference_signatures):
                if not isinstance(self._references[i].datatype,
                                  UnsupportedType):
                    continue
                if self._defsout[sig]:
                    self._killed[sig].extend(self._defsout[sig])
                    self._defsout[sig] = []
                self._defsout[sig].append(reference)
        else:
            # Otherwise all other UnsupportedType References count as a read
            # to all UnsupportedType inputs.
            for i, sig in enumerate(self._reference_signatures):
                if not isinstance(self._references[i].datatype,
                                  UnsupportedType):
                    continue
                if not self._defsout[sig]:
                    self._uses[sig].append(reference)

    def _check_backward_parent_codeblock(self, reference: Reference) -> None:
        """
        Updates the defsout and killed dicts when a Codeblock is found
        as a parent of a Reference during _compute_backward_uses.

        :param reference: The Reference contained in a CodeBlock.

        """
        for i, ref in enumerate(self._references[:]):
            if ref.symbol.is_automatic:
                continue  # We use the standard reference logic
            # If not, assume the worst for a CodeBlock and we count
            # them as killed and defsout and uses.
            sig = self._reference_signatures[i]
            if self._defsout[sig]:
                self._killed[sig].extend(self._defsout[sig])
                self._defsout[sig] = []
            self._defsout[sig].append(reference)

    def _compute_backward_uses(self, basic_block_list: list[Node]) -> None:
        """
        Compute the backward uses for self._reference for the
        basic_block_list provided. This function will not work
        correctly if there is control flow inside the
        basic_block_list provided.
        The basic_block_list will be reversed to find the backward
        accesses.
        Reads to the reference that occur before a write will
        be added to the self._uses array, the earliest write will
        be provided as self._defsout and all previous writes
        will be inside self._killed.

        :param basic_block_list: The list of nodes that make up the basic
                                 block to find the forward uses in.

        :raises NotImplementedError: If a GOTO statement is found in the code
                                     region.
        """
        # For a basic block we will only ever have one defsout per reference.
        self._defsout = {}
        for sig in self._reference_signatures:
            self._defsout[sig] = []
        # Working backwards so reverse the basic_block_list
        basic_block_list.reverse()
        stop_position = self._stop_point
        for region in basic_block_list:
            region_list = region.walk((Reference, Call, CodeBlock, Return))
            # If the region contains any Return, Exit or Cycle statements then
            # we modify the stop position to only look at statements that
            # occur before this statement.
            # This doesn't work correctly if the Reference that
            # is having its backwards dependencies analysed occurs after
            # one of these such statements in a basic block, however
            # since they're unreachable maybe we don't care?
            for reference in region_list:
                if isinstance(reference, Return):
                    stop_position = min(reference.abs_position, stop_position)
                if isinstance(reference, CodeBlock):
                    if (reference.contains_exit_stmt() or
                            reference.contains_cycle_stmt()):
                        stop_position = min(
                            reference.abs_position, stop_position
                        )
        for region in basic_block_list:
            region_list = region.walk((Reference, Call, CodeBlock, Return))
            # Reverse the list
            region_list.reverse()
            for reference in region_list:
                # Store the position instead of computing it twice.
                abs_pos = reference.abs_position
                if abs_pos < self._start_point or abs_pos >= stop_position:
                    continue
                # If its parent is an inquiry function then it's neither
                # a read nor write if it's the first argument.
                if (isinstance(reference.parent, IntrinsicCall) and
                        reference.parent.is_inquiry and
                        reference.parent.arguments[0] is reference):
                    continue
                if isinstance(reference.parent, CodeBlock):
                    self._check_backward_parent_codeblock(reference)
                if isinstance(reference, CodeBlock):
                    # CodeBlocks only find symbols, so we can only do as good
                    # as checking the symbol - this means we can get false
                    # positives for structure accesses inside CodeBlocks.
                    if reference.contains_goto_stmt():
                        raise NotImplementedError(
                            "DefinitionUseChains can't handle code containing"
                            " GOTO statements."
                        )
                    self._check_backward_codeblock(reference)
                elif isinstance(reference, Call):
                    self._check_backward_call(reference)
                # If we have a reference whose datatype is an
                # UnsupportedType then we must assume it is aliased and
                # therefore can access any other UnsupportedType Reference.
                elif isinstance(reference.datatype, UnsupportedType):
                    self._check_backward_unsupported_type(reference)
                elif DefinitionUseChain._find_matching_signature(
                        reference.get_signature_and_indices()[0],
                        self._reference_signatures
                ):
                    matched_sig = DefinitionUseChain._find_matching_signature(
                        reference.get_signature_and_indices()[0],
                        self._reference_signatures
                    )
                    self._check_backward_matched_reference(reference, matched_sig)

    def find_backward_accesses(self) -> dict[Signature, list[Node]]:
        """
        Find all the backward accesses for the reference defined in this
        DefinitionUseChain.
        Backward accesses are all of the prior References or Calls that read
        or write to the symbol of the reference up to the point that a
        write to the symbol is guaranteed to occur.
        DUC assumes that any control flow might not be taken, so writes
        that occur inside control flow do not end the backward access
        chain.

        :returns: the backward accesses of the reference given to this
                  DefinitionUseChain
        """
        if len(self._references) == 0:
            return {}
        # Compute the abs position caches as we'll use these a lot.
        # The compute_cached_abs_position will only do this if needed
        # so we don't need to check here.
        self._references[0].compute_cached_abs_positions()

        # Setup the start and stop positions
        save_start_position = self._start_point
        save_stop_position = self._stop_point
        # If there is no set start point, then we look for all accesses after
        # the Reference.
        if self._stop_point is None:
            # If the references are children of a Call, then we can start
            # from after the Call as the Fortran rules guarantee no aliasing
            # in Call arguments.
            ancestor_call = self._references[0].ancestor(Call)
            if self._references[0].ancestor(Call) is not None:
                self._stop_point = ancestor_call.abs_position
            else:
                # Find the min abs position, as all of these are contained in
                # the same parent. We stop before any of the provided
                # references, as for a statement such as 'b = a + a' we don't
                # want to return any of the References to 'a' if both of the
                # 'a' References are provided as an input to the DUC.
                self._stop_point = min(list(self._references_abs_pos.values()))
        # If there is no set start point, then any Reference
        # before the stop point can potentially be a backward access.
        if self._start_point is None:
            self._start_point = self._scope[0].abs_position
        if not self.is_basic_block:
            # If this isn't a basic block, then we find all of the basic
            # blocks.
            control_flow_nodes, basic_blocks = self._find_basic_blocks(
                self._scope
            )
            chains = []
            # Now add all the other standardly handled basic_blocks to the
            # list of chains.
            for cfn, block in zip(control_flow_nodes[:], basic_blocks):
                # If we have a basic block with no children then skip it,
                # e.g. for an if block with no code before the else
                # statement.
                if len(block) == 0:
                    # We need to remove the corresponding control_flow_node
                    # to keep the chains and control_flow_node arrays
                    # associated correctly.
                    control_flow_nodes.remove(cfn)
                    continue
                # Create a copy of the list as it can modify elements
                # in the list.
                chain = DefinitionUseChain(
                    self._references[:],
                    block,
                    start_point=self._start_point,
                    stop_point=self._stop_point,
                )
                chains.append(chain)
            # If this is the top level access, we need to check if the
            # reference has an ancestor loop. If it does, we find the
            # highest ancestor Loop in the tree and add a
            # DefinitionUseChain block at the start to search for things
            # before the Reference that can also be looped back to.
            # We should probably have this be any top level time this is
            # called but thats hard to otherwise track.
            if (
                isinstance(self._scope[0], Routine)
                or self._scope[0] is self._references[0].root
            ):
                # Check if there is an ancestor Loop/WhileLoop.
                ancestor = self._references[0].ancestor((Loop, WhileLoop))
                while ancestor is not None:
                    # Create a basic block for the ancestor Loop.
                    body = ancestor.loop_body.children[:]
                    # Find the stop point - this needs to be the last node
                    # in the ancestor loop
                    sub_stop_point = (
                        ancestor.get_last_descendant_node().abs_position + 1
                    )
                    # We make a copy of the reference to have a detached
                    # node to avoid handling the special cases based on
                    # the parents of the reference.
                    if self._references[0].ancestor(Assignment) is not None:
                        sub_start_point = self._references[0].ancestor(
                            Assignment
                        ).abs_position
                    else:
                        sub_start_point = min(list(
                            self._references_abs_pos.values()
                        ))
                    # If we have a basic block with no children then skip it,
                    # e.g. for an if block with no code before the else
                    # statement.
                    if len(body) > 0:
                        chain = DefinitionUseChain(
                            [ref.copy() for ref in self._references],
                            body,
                            start_point=sub_start_point,
                            stop_point=sub_stop_point,
                        )
                        # If the ancestor is a Loop, we need to add the chain
                        # before immediately before it in the list, so the
                        # variable_reference is accessed before the loop body
                        # after the list of chains is reversed later.
                        if isinstance(ancestor, Loop):
                            for i, l_chain in enumerate(chains[:]):
                                var_ref = ancestor.variable_reference
                                # Check if any of the References in any of the
                                # scope nodes of the chain are the Loop
                                # variable.
                                refs = []
                                if l_chain._scope is not None:
                                    for scope in l_chain._scope[:]:
                                        refs.extend(scope.walk(Reference))
                                if any([ref is var_ref for ref in refs]):
                                    chains.insert(i, chain)
                                    control_flow_nodes.insert(i, ancestor)
                                    break
                        else:
                            chains.append(chain)
                            control_flow_nodes.append(ancestor)
                    # If it's a while loop, create a basic block for the while
                    # condition.
                    if isinstance(ancestor, WhileLoop):
                        sub_stop_point = ancestor.loop_body.abs_position
                        chain = DefinitionUseChain(
                            [ref.copy() for ref in self._references],
                            [ancestor.condition],
                            start_point=ancestor.abs_position,
                            stop_point=sub_stop_point,
                        )
                        control_flow_nodes.append(None)
                        chains.append(chain)
                    ancestor = ancestor.ancestor((Loop, WhileLoop))

                # Check if there is an ancestor Assignment.
                ancestor = self._references[0].ancestor(Assignment)
                if ancestor is not None:
                    # If the reference is not the lhs then we can ignore
                    # the RHS.
                    if any([ancestor.lhs is ref for ref in self._references]):
                        end = ancestor.get_last_descendant_node()
                        # Add the rhs as a potential basic block with
                        # different start and stop positions.
                        chain = DefinitionUseChain(
                            [ancestor.lhs.copy()],
                            ancestor.rhs.children[:],
                            start_point=ancestor.rhs.abs_position,
                            stop_point=end.abs_position,
                        )
                        index = len(chains)
                        control_flow_nodes.insert(index, None)
                        chains.append(chain)
                        # N.B. For now this assumes that for an expression
                        # b = a * a, that prev/next_access to the first
                        # Reference to a should not return the second
                        # Reference to a.

            # For backwards we want to reverse the order.
            chains.reverse()
            control_flow_nodes.reverse()
            for i, chain in enumerate(chains):
                # Compute the defsout, killed and reaches for the block.
                chain.find_backward_accesses()
                cfn = control_flow_nodes[i]

                if cfn is None:
                    # We're outside a control flow region, updating the reaches
                    # here is to find all the reached nodes.
                    for sig in chain._reaches:
                        if sig in self._reference_signatures:
                            for ref in chain._reaches[sig]:
                                # Add unique references to reaches. Since
                                # we're not in a control flow region, we
                                # can't have added these references into the
                                # reaches array yet so they're guaranteed
                                # to be unique.
                                found = False
                                for ref2 in self._reaches[sig]:
                                    if ref is ref2:
                                        found = True
                                        break
                                if not found:
                                    self._reaches[sig].append(ref)
                    # If we have a defsout in the chain then we can stop as we
                    # will never get past the write as it's not conditional.
                    to_remove = []
                    for i, sig in enumerate(self._reference_signatures):
                        # Not all references are passed into all subchains.
                        if sig in chain.defsout:
                            if len(chain.defsout[sig]) > 0:
                                self._defsout[sig].extend(chain.defsout[sig])
                                to_remove.append(i)
                    for i in to_remove[::-1]:
                        self._references.pop(i)
                        self._reference_signatures.pop(i)
                    # If we have found an end point for all references then
                    # we can stop.
                    if len(self._references) == 0:
                        # Reset the start and stop points before returning
                        # the result.
                        self._start_point = save_start_position
                        self._stop_point = save_stop_position
                        return self._reaches
                else:
                    # We assume that the control flow here could be 'not
                    # taken', i.e. that this doesn't kill the chain.
                    # TODO #2760: In theory we could analyse loop structures
                    # or if block structures to see if we're guaranteed to
                    # write to the symbol.
                    for sig in chain._reaches:
                        if sig in self._reference_signatures:
                            for ref in chain._reaches[sig]:
                                found = False
                                for ref2 in self._reaches[sig]:
                                    if ref is ref2:
                                        found = True
                                        break
                                if not found:
                                    self._reaches[sig].append(ref)
        else:
            # Check if there is an ancestor Assignment.
            ancestor = self._references[0].ancestor(Assignment)
            if ancestor is not None:
                # If we get here to check the start part of a loop we need
                # to handle this differently.
                # If no reference is the lhs then we can skip the rhs when
                # searching backwards..
                if all([ancestor.lhs is not ref for ref in self._references]):
                    pass
                elif ancestor.rhs is self._scope[0] and len(self._scope) == 1:
                    # If the ancestor RHS is the scope of this chain then we
                    # do nothing.
                    pass
                else:
                    # Add the rhs as a potential basic block with different
                    # start and stop positions. This only needs to be computed
                    # for the Reference on the LHS of the ancestor assignment.
                    chain = DefinitionUseChain(
                        [ancestor.lhs],
                        [ancestor.rhs],
                        start_point=ancestor.rhs.abs_position,
                        stop_point=sys.maxsize,
                    )
                    # Find any backward_accesses in the rhs.
                    chain.find_backward_accesses()
                    for sig in chain._reaches:
                        for ref in chain._reaches[sig]:
                            self._reaches[sig].append(ref)

            # We can compute the rest of the accesses
            self._compute_backward_uses(self._scope)
            for sig in self._reference_signatures:
                for ref in self._uses[sig]:
                    self._reaches[sig].append(ref)
                # If this block doesn't kill any accesses, then we add the
                # defsout into the reaches array.
                if len(self.killed[sig]) == 0:
                    for ref in self._defsout[sig]:
                        self._reaches[sig].append(ref)
                else:
                    # If this block killed any accesses, then the first element
                    # of the killed writes is the access that we're
                    # dependent with.
                    self._reaches[sig].append(self.killed[sig][0])

        # Reset the start and stop points before returning the result.
        self._start_point = save_start_position
        self._stop_point = save_stop_position
        return self._reaches
