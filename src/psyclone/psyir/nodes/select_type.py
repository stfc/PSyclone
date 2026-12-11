# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains the SelectType node implementation.'''

from psyclone.core import AccessType, VariablesAccessMap
from psyclone.errors import GenerationError
from psyclone.psyir.nodes.branching_node import BranchingNode
from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.reference import Reference
from psyclone.psyir.nodes.schedule import Schedule
from psyclone.psyir.nodes.type_guard import TypeGuard


class SelectType(BranchingNode):
    '''
    Node representing an SelectType block within the PSyIR. It may have any
    number of TypeGuard children.

    '''

    # Textual description of the node.
    _children_valid_format = "Reference, TypeGuard+"
    _text_name = "SelectType"
    _colour = "red"

    @property
    def branches(self) -> tuple[Schedule, ...]:
        """
        :returns: the mutually exclusive branch bodies in source order.
        """
        return tuple(guard.body for guard in self.typeguards)

    @property
    def selection_expressions(self) -> tuple[Node, ...]:
        """
        :returns: value expressions evaluated to select a branch.
        """
        return (self.selector, )

    @property
    def is_exhaustive(self) -> bool:
        """
        :returns: whether a branch is guaranteed to be selected.
        """
        return any(
            guard.type_guard_type == TypeGuard.TypeGuardType.CLASS_DEFAULT
            for guard in self.children[1:])

    @property
    def selector(self) -> Node:
        """
        :returns: the selector of this SelectType expression.
        """
        return self.children[0]


    @property
    def typeguards(self) -> list[Node]:
        """
        :returns: the typeguard children of this SelectType expression.
        """
        return self.children[1:]

    @staticmethod
    def _validate_child(position: int, child: Node) -> bool:
        '''
        :param position: the position to be validated.
        :param child: a child to be validated.

        :return: whether the given child and position are valid for this node.

        '''
        return ((position == 0 and isinstance(child, Reference)) or
                (position > 0 and isinstance(child, TypeGuard)))

    @staticmethod
    def create(variable: Reference, typeguards: list[TypeGuard]) -> "SelectType":
        '''
        Creates a SelectType from its TypeGuard children.

        :param typeguards: a list containing the TypeGuard children of the new
                        SelectType.

        :raises GenerationError: if typeguards it not a list.

        :returns: a new SelectType containing the provided TypeGuard children.
        '''
        if not isinstance(typeguards, list):
            raise GenerationError(
                f"typeguards argument in create method of SelectType class "
                f"should be a list but found '{type(typeguards).__name__}'."
            )

        select_type = SelectType()
        select_type.children = [variable] + typeguards
        return select_type

    def __str__(self) -> str:
        '''
        :returns the string representation of this node.
        '''
        name = self._text_name
        result = f"{name}[{str(self.children[0])}]\n"
        for node in self.children[1:]:
            result += str(node) + "\n"
        result += f"End {name}"
        return result

    def reference_accesses(self) -> VariablesAccessMap:
        '''
        :returns: a map of all the symbol accessed inside this node, the
            keys are Signatures (unique identifiers to a symbol and its
            structure accessors) and the values are AccessSequence
            (a sequence of AccessTypes).

        '''
        # The Reference is an inquiry
        var_accesses = self.children[0].reference_accesses()
        sig, _ = self.children[0].get_signature_and_indices()
        var_accesses[sig][0].access_type = AccessType.INQUIRY
        for child in self.children[1:]:
            var_accesses.update(child.reference_accesses())

        return var_accesses


__all__ = ["SelectType"]
