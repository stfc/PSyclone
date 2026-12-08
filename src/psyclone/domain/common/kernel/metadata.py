# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council.
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Common Kernel Metadata interface and utilities to validate and normalise
them."""

from __future__ import annotations

from abc import ABC, abstractmethod
from typing import Iterable, Optional, TYPE_CHECKING

from psyclone.parse.utils import ParseError
from psyclone.psyir.frontend.fortran import FortranReader
from psyclone.psyir.nodes import (
    Container, FileContainer, Literal, Node, Reference, Routine)
from psyclone.psyir.symbols import (
    ArrayType, DataTypeSymbol, StructureType)

if TYPE_CHECKING:
    from psyclone.psyir.symbols import DataSymbol


class KernelMetadata(ABC):
    """Common abstract interface to be implemented by each DSL."""

    # Even if this is an abstract class, common attribute should be
    # defined here so common methods can use them. These need to
    # be declared again in concrete implementations.
    name: Optional[str]
    procedure_name: Optional[str] = None

    @classmethod
    @abstractmethod
    def create_from_psyir(
            cls,
            psyir: DataTypeSymbol,
    ) -> KernelMetadata:
        """ Given a Fortran derived type create the metadata that it encodes.

        :param psyir: metadata type symbol containing its declaration.

        :returns: the DSL-specific metadata parsed from the declaration.

        :raises TypeError: if the supplied PSyIR has an unsupported type.
        :raises ParseError: if the metadata declaration is invalid.
        """

    @classmethod
    @abstractmethod
    def find_symbol(
            cls,
            psyir: Node,
            name: Optional[str] = None,
    ) -> tuple[Container, DataTypeSymbol]:
        """Find the containing module and metadata symbol for a kernel.

        API-specific naming and discovery rules apply here.

        :param psyir: the complete kernel PSyIR tree.
        :param name: optional metadata type name; API naming rules apply if
            omitted.

        :returns: the containing module and selected metadata symbol.

        :raises ParseError: if the required metadata declaration cannot be
            identified.
        """

    @staticmethod
    def _find_symbols(
            psyir: Node,
            name: Optional[str] = None,
    ) -> list[tuple[Container, DataTypeSymbol]]:
        """Utility method for the APIs find_symbol implementation that lists
        all the possible candidates. Final decisions are API-specific.

        :param psyir: the PSyIR tree to search.
        :param name: optional metadata type name to match, ignoring case.

        :returns: matching module and metadata-symbol pairs in traversal order.

        :raises TypeError: if psyir is not a PSyIR node.
        """
        if not isinstance(psyir, Node):
            raise TypeError(
                f"Expected PSyIR Node but found '{type(psyir).__name__}'."
            )
        result = []
        for container in psyir.walk(Container):
            if isinstance(container, FileContainer):
                continue
            for symbol in container.symbol_table.symbols:
                # pylint: disable=too-many-boolean-expressions
                if (isinstance(symbol, DataTypeSymbol) and
                        isinstance(symbol.datatype, StructureType) and
                        symbol.datatype.extends and
                        (symbol.datatype.extends.name.lower() ==
                         "kernel_type") and
                        (name is None or symbol.name.lower() == name.lower())):
                    result.append((container, symbol))
        return result

    @abstractmethod
    def resolve_procedures(
            self,
            container: Container,
    ) -> tuple[str, tuple[Routine, ...]]:
        """ Given a container, resolve which is the procedure name and
        the implementation(s) that represent the kernel code associated with
        this metadata.

        :param container: the module containing the kernel implementation.

        :returns: the resolved procedure name and implementing routines.

        :raises ParseError: if the implementation cannot be resolved.
        """

    @property
    @abstractmethod
    def algorithm_arg_count(self) -> int:
        """:returns: the number of algorithm-layer arguments."""

    @abstractmethod
    def fortran_string(self) -> str:
        """:returns: the metadata as a Fortran derived-type declaration."""

    def lower_to_psyir(self) -> DataTypeSymbol:
        """:returns: a language-level PSyIR symbol for this metadata."""
        source = (f"module metadata_mod\n{self.fortran_string()}"
                  f"end module metadata_mod\n")
        container = next(
            node for node in FortranReader().psyir_from_source(source).walk(
                Container) if not isinstance(node, FileContainer))
        return container.symbol_table.lookup(self.name)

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
            f"Expected a metadata name or literal but found "
            f"'{type(node).__name__}'"
            f" in '{node.debug_string() if node else None}'."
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
                f"Expected kernel metadata to use StructureType but found "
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
    ) -> str:
        """Validate and lower-case one metadata name.

        :param value: the metadata string to normalise.
        :param description: the name of the metadata property for diagnostics.
        :param valid_values: optional collection of permitted lower-case
            values.

        :returns: the validated lower-case string.

        :raises TypeError: if value is not a string.
        :raises ValueError: if the normalised value is not permitted.
        """
        if not isinstance(value, str):
            raise TypeError(
                f"Expected {description} to be a string but found "
                f"'{type(value).__name__}'."
            )
        result = value.lower()
        if valid_values and result not in valid_values:
            raise ValueError(
                f"Expected {description} to be one of {valid_values} "
                f"but found '{result}'."
            )
        return result


__all__ = ["KernelMetadata"]
