# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains the SelectType node implementation.'''

from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.nodes.branching_node import BranchingNode
from psyclone.psyir.nodes.datanode import DataNode
from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.reference import Reference
from psyclone.psyir.nodes.schedule import Schedule
from psyclone.psyir.nodes.type_guard import TypeGuard


class SelectType(BranchingNode):
    '''
    Node representing a SelectType block within the PSyIR. It has a Reference
    selector child followed by zero or more TypeGuard children.

    '''

    # Textual description of the node.
    _children_valid_format = "Reference, TypeGuard*"
    _text_name = "SelectType"
    _colour = "red"

    @property
    def branches(self) -> tuple[Schedule, ...]:
        """
        :returns: the mutually exclusive branch bodies in source order.
        """
        return tuple(guard.body for guard in self.typeguards)

    @property
    def discriminant(self) -> DataNode:
        """
        :returns: the expression evaluated to choose a branch.
        """
        return self.selector

    @property
    def is_exhaustive(self) -> bool:
        """
        :returns: whether a branch is guaranteed to be selected.
        """
        return any(
            guard.type_guard_type == TypeGuard.TypeGuardType.CLASS_DEFAULT
            for guard in self.typeguards)

    @property
    def selector(self) -> Reference:
        """
        :returns: the selector of this SelectType expression.

        :raises InternalError: if the SelectType node does not have at least
            1 child.
        """
        if len(self.children) < 1:
            raise InternalError(
                f"SelectType malformed or incomplete. It should have at least "
                f"1 child but found {len(self.children)}."
            )
        return self.children[0]

    @property
    def typeguards(self) -> list[TypeGuard]:
        """
        :returns: the typeguard children of this SelectType expression.
        """
        return self.children[1:]

    @staticmethod
    def _validate_child(position: int, child: Node) -> bool:
        '''
        :param position: the position to be validated.
        :param child: a child to be validated.

        :returns: whether the given child and position are valid for this node.

        '''
        return ((position == 0 and isinstance(child, Reference)) or
                (position > 0 and isinstance(child, TypeGuard)))

    @staticmethod
    def create(variable: Reference, typeguards: list[TypeGuard]) -> "SelectType":
        '''
        Creates a SelectType from a selector variable and its TypeGuard
        children.

        :param variable: the selector reference for the new SelectType.
        :param typeguards: a list containing the TypeGuard children of the new
            SelectType.

        :returns: a new SelectType containing the provided selector and
            TypeGuard children.

        :raises GenerationError: if typeguards is not a list.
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
        :returns: the string representation of this node.
        '''
        name = self._text_name
        result = f"{name}[{str(self.selector)}]\n"
        for guard in self.typeguards:
            result += str(guard) + "\n"
        result += f"End {name}"
        return result


__all__ = ["SelectType"]
