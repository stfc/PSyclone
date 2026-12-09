# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council.
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

""" Defines the Kernel object and the PSyIR node that encapsulates a Kernel."""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any, Optional

from psyclone.domain.common.kernel.metadata import KernelMetadata
from psyclone.parse.utils import ParseError
from psyclone.psyir.nodes import Container, FileContainer, Node, Routine
from psyclone.psyir.symbols import (
    DataTypeSymbol, GenericInterfaceSymbol, StructureType, SymbolTable)


@dataclass(frozen=True)
class Kernel:
    """The PSyIR of a kernel implementation together with its metadata.

    The resolved procedure name must be supplied during construction.
    """

    metadata: KernelMetadata
    procedure_name: str
    psyir: Optional[Node] = None
    procedures: tuple[Routine, ...] = ()

    def __post_init__(self) -> None:
        """Validate the common kernel-information container.

        :raises TypeError: if metadata or procedures have unsupported types.
        :raises TypeError: if the procedure name is not a string.
        :raises ValueError: if the procedure name is empty.
        """
        if not isinstance(self.metadata, KernelMetadata):
            raise TypeError(
                "Kernel metadata must implement KernelMetadata but "
                f"found '{type(self.metadata).__name__}'."
            )
        if not isinstance(self.procedures, tuple) or not all(
                isinstance(procedure, Routine)
                for procedure in self.procedures):
            raise TypeError(
                "Kernel procedures must be a tuple of Routines.")

        if not isinstance(self.procedure_name, str):
            raise TypeError(
                f"Kernel procedure name must be a string but found "
                f"{type(self.procedure_name).__name__}."
            )
        if not self.procedure_name:
            raise ValueError("Kernel procedure name must not be empty.")

    @classmethod
    def create_from_psyir(
            cls,
            metadata_type: type[KernelMetadata],
            psyir: Node,
            name: Optional[str] = None,
    ) -> Kernel:
        """Assemble metadata and implementation from complete kernel PSyIR.

        :param metadata_type: the KernelMetadata subclass to construct.
        :param psyir: the complete kernel PSyIR tree.
        :param name: optional metadata type name.

        :returns: the metadata, source PSyIR and resolved implementations.

        :raises TypeError: if the PSyIR or metadata class is unsupported.
        :raises ParseError: if metadata validation or procedure resolution
            fails.
        """
        if (not isinstance(metadata_type, type) or
                not issubclass(metadata_type, KernelMetadata)):
            raise TypeError(
                "Expected a KernelMetadata subclass but found "
                f"'{metadata_type}'.")
        container, symbol = cls.find_symbol(psyir, name=name)
        try:
            metadata = metadata_type.create_from_psyir(symbol)
        except (TypeError, ValueError) as err:
            raise ParseError(
                f"Invalid kernel metadata in '{symbol.name}': {err}") from err
        procedure_name, implementations = cls.resolve_procedures(
            container, metadata)
        return cls(metadata, procedure_name=procedure_name, psyir=psyir,
                   procedures=implementations)

    @staticmethod
    def find_symbol(
            psyir: Node,
            name: str | None = None,
    ) -> tuple[Container, DataTypeSymbol]:
        """Find the module and metadata symbol using the naming convention.

        :param psyir: the complete kernel PSyIR.
        :param name: metadata type name, or infer ``*_type`` from the single
            ``*_mod`` module when omitted.

        :returns: the containing module and metadata symbol.
        :raises TypeError: if psyir is not a PSyIR node.
        :raises ParseError: if discovery fails.
        """
        if not isinstance(psyir, Node):
            raise TypeError(
                f"Expected PSyIR Node but found '{type(psyir).__name__}'.")
        containers = [
            node for node in psyir.walk(Container)
            if not isinstance(node, FileContainer)
        ]
        if not containers:
            raise ParseError(
                "The file does not contain a module. Is it a Kernel file?"
            )
        if name is None:
            if len(containers) != 1:
                raise ParseError(
                    "A metadata name is required for multiple modules."
                )
            module_name = containers[0].name
            if not module_name.lower().endswith("_mod"):
                raise ParseError(
                    f"Module name '{module_name}' does not have '_mod' as "
                    f"an extension."
                )
            name = module_name[:-4] + "_type"
        matches = [
            (container, symbol)
            for container in containers
            for symbol in container.symbol_table.symbols
            if symbol.name.lower() == name.lower()
            and isinstance(symbol, DataTypeSymbol)
            and isinstance(symbol.datatype, StructureType)
            and symbol.datatype.extends
            and symbol.datatype.extends.name.lower() == "kernel_type"
        ]
        if not matches:
            raise ParseError(f"Kernel type {name} does not exist.")
        if len(matches) > 1:
            raise ParseError(f"Kernel type {name} is not unique.")
        return matches[0]

    @staticmethod
    def resolve_procedures(
            container: Container,
            metadata: KernelMetadata,
    ) -> tuple[str, tuple[Routine, ...]]:
        """ Resolve this kernel's procedure implementations from its module.

        :param container: the module containing the kernel.
        :param metadata: the associated kernel metadata.

        :returns: the resolved procedure name and tuple of implementations.

        :raises ParseError: if the implementation cannot be resolved.
        """
        procedure_name = metadata.procedure_name
        routines = tuple(container.walk(Routine))
        if procedure_name:
            implementations = tuple(
                routine
                for routine in routines
                if routine.name.lower() == procedure_name.lower()
            )
            if not implementations:
                raise ParseError(
                    f"Kernel subroutine '{procedure_name}' not found."
                )
            return procedure_name.lower(), implementations
        interfaces = [
            symbol
            for symbol in container.symbol_table.symbols
            if isinstance(symbol, GenericInterfaceSymbol)
        ]
        if len(interfaces) != 1:
            raise ParseError(
                f"Kernel '{metadata.name}' requires exactly one generic "
                f"interface when it has no type-bound procedure."
            )
        interface = interfaces[0]
        names = {
            info.symbol.name.lower()
            for info in interface.routines
            if info.from_container
        }
        implementations = tuple(
            routine for routine in routines if routine.name.lower() in names
        )
        if len(implementations) != len(names):
            raise ParseError(
                f"Not all procedures for interface '{interface.name}' exist."
            )
        return interface.name.lower(), implementations


class KernelContainer(Container):
    ''' Container that encapsulates a PSyKAl kernel.

    :param name: the name of the container.
    :param metadata: the metadata object.
    :param kwargs: additional keyword arguments to pass to parent
        constructor.

    '''
    def __init__(self, name: str, metadata: KernelMetadata,
                 **kwargs: Any) -> None:
        super().__init__(name, **kwargs)
        # The metadata object capturing kernel metadata.
        self._metadata = metadata

    @classmethod
    def create(
        cls,
        name: str,
        metadata: KernelMetadata,
        symbol_table: SymbolTable,
        children: list[Node],
    ) -> KernelContainer:
        '''Create a kernel Container instance given a name, metadata, a symbol
        table and a list of child nodes.

        :param name: the name of the Container.
        :param metadata: the metadata object.
        :param symbol_table: the symbol table associated with this Container.
        :param children: a list of PSyIR nodes contained in the Container.
            These must be Containers or Routines.

        :returns: an instance of `cls`.

        '''
        return cls(name, metadata, children=children,
                   symbol_table=symbol_table.detach())

    @property
    def metadata(self) -> KernelMetadata:
        '''
        :returns: the kernel metadata object.
        '''
        return self._metadata

    def lower_to_language_level(self) -> Container:
        '''Lower this domain-specific container to language level psyir.

        :returns: the lowered version of this node.

        '''
        # pylint: disable=import-outside-toplevel
        from psyclone.psyir.frontend.fparser2 import Fparser2Reader
        # Parse the metadatafortran_string declaration directly into this
        # container so references resolve against its existing symbols.
        reader = Fparser2Reader(free_form=True)
        declaration = reader.generate_parse_tree_from_source(
            self.metadata.fortran_string(), partial_code="specs")
        reader.process_declarations(self, declaration.children, [])

        # Replace this kernel container with a generic container
        children = self.pop_all_children()
        generic_container = Container.create(
            self.name, self.symbol_table.detach(), children)
        self.replace_with(generic_container)
        return generic_container


__all__ = ["Kernel", "KernelContainer"]
