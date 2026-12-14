# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains the TypeGuard node implementation.'''

from enum import Enum
from typing import Any

from psyclone.core import AccessType, Signature, VariablesAccessMap
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.commentable_mixin import CommentableMixin
from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.schedule import Schedule
from psyclone.psyir.symbols import (
    DataType,
    DataTypeSymbol,
    Symbol,
    SymbolTable,
)


class TypeGuard(Node, CommentableMixin):
    '''
    Node representing a TypeGuard clause within a
    :py:class:`psyclone.psyir.nodes.SelectType` node. It has a single
    :py:class:`psyclone.psyir.nodes.Schedule` child containing its body.

    :param type_guard_type: the type of TypeGuard clause this represents.
    :param comparison_type: the datatype that this TypeGuard compares to
        (must be ``None`` for ``CLASS_DEFAULT`` and non-``None`` otherwise).

    :raises TypeError: if ``type_guard_type`` is not a ``TypeGuardType``, or
        ``comparison_type`` is not a ``DataTypeSymbol``, ``DataType``, or
        ``None``.
    :raises ValueError: if ``comparison_type`` is inconsistent with
        ``type_guard_type``.

    '''

    # Textual description of the node.
    _children_valid_format = "Schedule"
    _text_name = "TypeGuard"
    _colour = "red"

    class TypeGuardType(Enum):
        '''Enum representing the possible types of a TypeGuard clause.'''
        TYPE_IS = 1
        CLASS_IS = 2
        CLASS_DEFAULT = 3

    _type_guard_mapping: dict[TypeGuardType, str] = {
            TypeGuardType.TYPE_IS: "type is",
            TypeGuardType.CLASS_IS: "class is",
            TypeGuardType.CLASS_DEFAULT: "class default",
    }

    def __init__(self, type_guard_type: TypeGuardType,
                 comparison_type: DataTypeSymbol | DataType | None,
                 **kwargs):
        super().__init__(**kwargs)
        if not isinstance(type_guard_type, TypeGuard.TypeGuardType):
            raise TypeError(
                f"A TypeGuard needs a TypeGuardType as the type_guard_type "
                f"but '{type_guard_type}' was provided."
            )
        self._type_guard_type = type_guard_type
        # Use the setter to validate comparison_type and its consistency with
        # type_guard_type.
        self.comparison_type = comparison_type

    def __eq__(self, other: Any) -> bool:
        '''
        Checks whether this typeguard is equal to other. It is equal if
        the super.__eq__ is true and the type_guard_type and comparison_type
        are the same.

        :param other: the object to check equality to.

        :returns: whether other is equal to self.
        '''
        # The super class equal checks type equivalence.
        equal = super().__eq__(other)
        equal = equal and self.comparison_type == other.comparison_type
        equal = equal and self.type_guard_type == other.type_guard_type
        return equal

    def _refine_copy(self, other: "TypeGuard") -> None:
        '''Refine the object attributes when a shallow copy is not the most
        appropriate operation during a call to the copy() method.

        :param other: object we are copying from.

        '''
        if isinstance(other.comparison_type, DataType):
            self.comparison_type = other.comparison_type.copy()
        super()._refine_copy(other)

    @property
    def comparison_type(self) -> DataTypeSymbol | DataType | None:
        '''
        :returns: the datatype that this TypeGuard compares to.
        '''
        return self._comparison_type

    @comparison_type.setter
    def comparison_type(
        self, comparison_type: DataTypeSymbol | DataType | None
    ) -> None:
        '''
        Sets the datatype that this TypeGuard compares to.

        :param comparison_type: the datatype that this TypeGuard compares to.

        :raises TypeError: if the comparison_type input is the wrong type.
        :raises ValueError: if comparison_type is inconsistent with
            type_guard_type.
        '''
        if (comparison_type is not None and
                not isinstance(comparison_type, (DataTypeSymbol, DataType))):
            raise TypeError(f"A TypeGuard needs a DataTypeSymbol, DataType or "
                            f"None as the comparison type but "
                            f"'{comparison_type}' was provided.")
        if (self._type_guard_type == TypeGuard.TypeGuardType.CLASS_DEFAULT
                and comparison_type is not None):
            raise ValueError(
                f"A CLASS_DEFAULT TypeGuard must have a comparison_type of "
                f"None, but '{comparison_type}' was provided."
            )
        if (self._type_guard_type != TypeGuard.TypeGuardType.CLASS_DEFAULT
                and comparison_type is None):
            raise ValueError(
                f"A '{self._type_guard_type.name}' TypeGuard requires a "
                f"DataTypeSymbol or DataType as comparison_type, not None."
            )
        self._comparison_type = comparison_type

    @property
    def type_guard_type(self) -> TypeGuardType:
        '''
        :returns: the type of this TypeGuard node.
        '''
        return self._type_guard_type

    @type_guard_type.setter
    def type_guard_type(self, type_guard_type: TypeGuardType) -> None:
        '''
        Sets the type of this TypeGuard node.

        :param type_guard_type: the type of this TypeGuard node.

        :raises TypeError: if the type_guard_type input is the wrong type.
        :raises ValueError: if type_guard_type is inconsistent with the current
            comparison_type.
        '''
        if not isinstance(type_guard_type, TypeGuard.TypeGuardType):
            raise TypeError(f"A TypeGuard needs a TypeGuardType as the "
                            f"type_guard_type but '{type_guard_type}' was "
                            f"provided.")
        if (type_guard_type == TypeGuard.TypeGuardType.CLASS_DEFAULT
                and self._comparison_type is not None):
            raise ValueError(
                f"Cannot set type_guard_type to CLASS_DEFAULT when "
                f"comparison_type is '{self._comparison_type}' "
                f"(expected None)."
            )
        if (type_guard_type != TypeGuard.TypeGuardType.CLASS_DEFAULT
                and self._comparison_type is None):
            raise ValueError(
                f"Cannot set type_guard_type to '{type_guard_type.name}' "
                f"when comparison_type is None."
            )
        self._type_guard_type = type_guard_type

    @staticmethod
    def _validate_child(position: int, child: Node) -> bool:
        '''
        :param position: the position to be validated.
        :param child: a child to be validated.

        :returns: whether the given child and position are valid for this node.

        '''
        return position == 0 and isinstance(child, Schedule)

    @property
    def body(self) -> Schedule:
        '''
        :returns: the Schedule containing the body of this TypeGuard.

        :raises InternalError: if the TypeGuard node does not have the correct
            number of children.
        '''
        if len(self.children) != 1:
            raise InternalError(
                f"TypeGuard malformed or incomplete. It should have 1 "
                f"child but found {len(self.children)}.")
        return self.children[0]

    @staticmethod
    def create(type_guard_type: TypeGuardType,
               comparison_type: DataType | DataTypeSymbol | None,
               children: list[Node]) -> "TypeGuard":
        '''
        Creates a TypeGuard from its type-guard kind, comparison type, and
        body statements.

        :param type_guard_type: the type of TypeGuard clause this represents.
        :param comparison_type: the datatype that this TypeGuard compares to.
        :param children: a list of Nodes contained in the body of the new
            TypeGuard.

        :returns: a TypeGuard representing the inputs.

        :raises GenerationError: if children is not a list.
        '''
        if not isinstance(children, list):
            raise GenerationError(
                f"children argument in create method of TypeGuard class "
                f"should be a list but found '{type(children).__name__}'."
            )
        is_type = TypeGuard(type_guard_type, comparison_type)
        is_body = Schedule(parent=is_type, children=children)
        is_type.children = [is_body]

        return is_type

    def __str__(self) -> str:
        '''
        :returns: the string representation of this node.
        '''
        name = "TypeGuard"
        name += f"[{self._type_guard_mapping[self.type_guard_type]}]"
        comparison_type = (self.comparison_type if self.comparison_type is not
                           None else "")
        result = f"{name}[{comparison_type}]\n"
        result += f"{str(self.body)}\n"
        result += "End TypeGuard"
        return result

    def reference_accesses(self) -> VariablesAccessMap:
        '''
        :returns: a map of all the symbol accessed inside this node, the
            keys are Signatures (unique identifiers to a symbol and its
            structure accessors) and the values are AccessSequence
            (a sequence of AccessTypes).

        '''
        var_accesses = VariablesAccessMap()
        # Find all the symbols in the comparison_type. They are CONSTANT
        # accesses.
        if isinstance(self.comparison_type, DataTypeSymbol):
            var_accesses.add_access(
                Signature(self.comparison_type.name),
                AccessType.CONSTANT,
                self,
            )
        elif self.comparison_type is not None:
            for symbol in self.comparison_type.get_all_accessed_symbols():
                var_accesses.add_access(
                    Signature(symbol.name), AccessType.CONSTANT, self
                )

        for child in self.children:
            var_accesses.update(child.reference_accesses())

        return var_accesses

    def replace_symbols_using(
        self,
        mapping: SymbolTable | dict[Symbol, Symbol]
    ) -> None:
        '''
        Replace Symbols referred to by this object's `comparison_type` with
        those in the supplied SymbolTable (or dictionary mapping original
        Symbols to replacements by identity). If there is no match for a
        given Symbol then it is left unchanged.

        :param mapping: the symbol table from which to get replacement
            symbols, or a dictionary mapping original Symbols to replacements
            by identity.

        '''
        if isinstance(self.comparison_type, DataTypeSymbol):
            self.comparison_type = self.comparison_type.get_replacement(
                mapping
            )
        elif self.comparison_type is not None:
            self.comparison_type.replace_symbols_using(mapping)

        super().replace_symbols_using(mapping)

    def get_all_accessed_symbols(self) -> set[Symbol]:
        '''
        :returns: a set of all the symbols accessed inside this TypeGuard.
        '''
        symbols = super().get_all_accessed_symbols()
        if isinstance(self.comparison_type, DataTypeSymbol):
            symbols.add(self.comparison_type)
        elif self.comparison_type is not None:
            symbols.update(self.comparison_type.get_all_accessed_symbols())
        return symbols


__all__ = ["TypeGuard"]
