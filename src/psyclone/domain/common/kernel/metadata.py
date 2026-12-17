# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Common Kernel Metadata interface and utilities to validate and normalise
them."""

from __future__ import annotations

from abc import ABC, abstractmethod
from collections.abc import Iterable
from typing import TYPE_CHECKING

from psyclone.parse.utils import ParseError
from psyclone.psyir.nodes import Literal, Node, Reference
from psyclone.psyir.symbols import (
    ArrayType,
    DataTypeSymbol,
    StructureType,
    SymbolTable,
)

if TYPE_CHECKING:
    from psyclone.psyir.symbols import DataSymbol


class KernelMetadata(ABC):
    """Common abstract interface to be implemented by each DSL."""

    # Even if this is an abstract class, common attribute should be
    # defined here so they are part of the common interface. These will
    # need to be declared again in concrete implementations.
    name: str
    procedure_name: str | None = None

    @classmethod
    @abstractmethod
    def create_from_psyir(
            cls,
            symbol: DataTypeSymbol,
    ) -> KernelMetadata:
        """ Given a Fortran derived type create the metadata that it encodes.

        :param symbol: type symbol declaration describing the metadata.

        :returns: the DSL-specific metadata parsed from the declaration.

        :raises TypeError: if the supplied PSyIR has an unsupported type.
        :raises ParseError: if the metadata declaration is invalid.
        """

    @property
    @abstractmethod
    def algorithm_arg_count(self) -> int:
        """:returns: the number of algorithm-layer arguments."""

    @abstractmethod
    def fortran_string(self) -> str:
        """:returns: the metadata as a Fortran derived-type declaration."""

    @staticmethod
    def get_value(node: Node) -> str:
        """Return a lower-case symbol name or literal value represented by the
        given PSyIR metadata node.

        :param node: a metadata reference or literal.

        :returns: the lower-case metadata name or literal value.

        :raises ParseError: if the node is neither a reference nor a literal.
        """
        if isinstance(node, Reference):
            return node.symbol.name.lower()
        if isinstance(node, Literal):
            return node.value.lower()
        raise ParseError(
            f"Expected a Metadata Name or Literal but found "
            f"'{node.debug_string()}'."
        )

    @staticmethod
    def get_array_values(
            component: DataSymbol | StructureType.ComponentType,
    ) -> tuple[Node, ...]:
        """ Validate a rank-one metadata component and return its values. For
        example:

        .. code-block:: fortran

            type(arg_type) :: meta_args(2) = (/            &
               arg_type(...),  &
               arg_type(...)  &
            /)

        :param component: the metadata array component.

        :returns: the values from the component's initialisation expression.

        :raises ParseError: if the array is not rank one with literal integer
            bounds, or its extent does not match the number of initial values.
        """
        component_type = component.datatype
        component_name = component.name
        if (not isinstance(component_type, ArrayType) or
                len(component_type.shape) != 1 or
                not isinstance(component_type.shape[0],
                               ArrayType.ArrayBounds) or
                not isinstance(component_type.shape[0].lower, Literal) or
                not isinstance(component_type.shape[0].upper, Literal)):
            raise ParseError(
                f"Metadata component '{component_name}' must be a "
                f"rank-one array with known bounds."
            )

        # Check that the bound is a compile-time known literal
        bounds = component_type.shape[0]
        try:
            extent = int(bounds.upper.value) - int(bounds.lower.value) + 1
        except ValueError as err:
            raise ParseError(
                f"Metadata component '{component_name}' must have a literal "
                f"extent."
            ) from err

        # Check that it has as many values as the array extent
        values = tuple(component.initial_value.children)
        if extent != len(values):
            raise ParseError(
                f"Metadata component '{component_name}' has extent {extent} "
                f"but its constructor contains {len(values)} values."
            )
        return values

    @staticmethod
    def get_structure(
            symbol: DataTypeSymbol,
    ) -> StructureType:
        """Validate a kernel metadata symbol extends 'kernel_type' and
        return its structure type. For example:

        .. code-block:: fortran

            type, public, extends(kernel_type) :: valid_kernel_type

        :param symbol: the metadata type symbol to validate.

        :returns: the structure datatype of the metadata declaration.

        :raises TypeError: if symbol is not a DataTypeSymbol with a
            StructureType.
        :raises ParseError: if the declared type does not extend kernel_type.
        """
        if not isinstance(symbol, DataTypeSymbol):
            raise TypeError(
                f"Expected a DataTypeSymbol but found "
                f"'{type(symbol).__name__}'."
            )
        if not isinstance(symbol.datatype, StructureType):
            raise TypeError(
                f"Expected kernel metadata to use 'StructureType' but found "
                f"'{type(symbol.datatype).__name__}'."
            )
        datatype = symbol.datatype
        if (not datatype.extends or
                datatype.extends.name.lower() != "kernel_type"):
            raise ParseError(
                "Kernel metadata must extend 'kernel_type'.")
        return datatype

    @staticmethod
    def get_label(
            value: str,
            description: str,
            valid_values: Iterable[str] | None = None,
            allow_positive_integer: bool = False,
    ) -> str:
        """Validate a Fortran name or an optional positive integer label.

        :param value: the metadata label to normalise.
        :param description: the name of the metadata property for nicer errors.
        :param valid_values: optional collection of permitted lower-case
            values. This restriction also applies to integer labels.
        :param allow_positive_integer: whether to accept a positive integer
            supplied as a decimal string.

        :returns: the validated lower-case string.

        :raises TypeError: if the label is not a string.
        :raises ValueError: if the label is invalid or not permitted.
        """
        if not isinstance(value, str):
            raise TypeError(
                f"Expected {description} to be a string but found "
                f"'{type(value).__name__}'."
            )
        result = value.lower()
        if allow_positive_integer and result.isdecimal():
            if int(result) <= 0:
                raise ValueError(
                    f"Expected {description} to be greater than zero.")
        else:
            try:
                SymbolTable.validate_name(result)
            except ValueError as err:
                if not allow_positive_integer:
                    raise
                raise ValueError(
                    f"Expected {description} to be a positive integer or a "
                    f"valid Fortran name but found '{result}'.") from err
        if valid_values and result not in valid_values:
            raise ValueError(
                f"Expected {description} to be one of {valid_values} "
                f"but found '{result}'."
            )
        return result
