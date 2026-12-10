# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains the ArrayConstructor node implementation.'''

from __future__ import annotations

from typing import TYPE_CHECKING

from psyclone.psyir.nodes.datanode import DataNode
from psyclone.psyir.symbols import (
    ArrayType,
    DataType,
    DataTypeSymbol,
    ScalarType,
    UnresolvedType,
)

if TYPE_CHECKING:
    from psyclone.psyir.nodes import Node


class ArrayConstructor(DataNode):
    '''
    Node representing an array constructor.
    '''

    # Textual description of the node.
    _children_valid_format = "[DataNode]*"
    _text_name = "ArrayConstructor"
    _colour = "yellow"

    def __init__(self, **kwargs):
        super().__init__(**kwargs)

    @staticmethod
    def create(elems: list[DataNode]) -> ArrayConstructor:
        '''Create an ArrayConstructor instance representing an array
        with the given elements.

        :param elems: the elements of the array being constructed.
        :returns: an ArrayConstructor instance.

        :raises GenerationError: if the arguments are not of the \
            expected type.
        '''
        array_cons = ArrayConstructor()
        for elem in elems:
            array_cons.children.append(elem)
        return array_cons

    @staticmethod
    def _validate_child(position: int, child: Node) -> bool:
        '''
        :param position: the position to be validated.
        :param child: a child to be validated.

        :return: whether the given child and position are valid for this node.
        '''
        return isinstance(child, DataNode)

    @property
    def datatype(self) -> DataType | DataTypeSymbol:
        '''
        :returns: the type of this array constructor.
        '''
        # The result of an array constructor is always a rank-1 array.
        # We look through the children to find the array-element type.
        elem_type = UnresolvedType()
        for child in self.children:
            if isinstance(child.datatype, ArrayType):
                elem_type = child.datatype.elemental_type
                break
            elif isinstance(child.datatype, ScalarType):
                elem_type = child.datatype
                break
            elif isinstance(child.datatype, DataTypeSymbol):
                elem_type = child.datatype
                break

        # In general, the array size of an array constructor is not known
        # statically, either due to use of implied do (which is not
        # yet supported in PSyIR), or due to a Reference to an array
        # whose size is not known statically, or due to a function/intrinsic
        # call. It would be possible to chase down these nodes to determine
        # a more precise size but it's not clear if it's worth the added
        # complexity. So for now, we uniformly return a runtime-known size.
        return ArrayType(elem_type, [ArrayType.Extent.ATTRIBUTE])

    def node_str(self, colour: bool = True) -> str:
        '''
        Construct a text representation of this node, optionally containing
        colour control codes.

        :param colour: whether or not to include colour control codes.

        :returns: description of this PSyIR node.
        '''
        return f"{self.coloured_name(colour)}[]"


# For AutoAPI documentation generation
__all__ = ['ArrayConstructor']
