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
from psyclone.psyir.nodes import Container, Node, Routine
from psyclone.psyir.symbols import SymbolTable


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
        if not isinstance(psyir, Node):
            raise TypeError(
                f"Expected PSyIR Node but found '{type(psyir).__name__}'.")
        if (not isinstance(metadata_type, type) or
                not issubclass(metadata_type, KernelMetadata)):
            raise TypeError(
                "Expected a KernelMetadata subclass but found "
                f"'{metadata_type}'.")
        container, symbol = metadata_type.find_symbol(psyir, name=name)
        try:
            metadata = metadata_type.create_from_psyir(symbol)
        except (TypeError, ValueError) as err:
            raise ParseError(
                f"Invalid kernel metadata in '{symbol.name}': {err}") from err
        procedure_name, implementations = metadata.resolve_procedures(
            container)
        return cls(metadata, procedure_name=procedure_name, psyir=psyir,
                   procedures=implementations)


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
