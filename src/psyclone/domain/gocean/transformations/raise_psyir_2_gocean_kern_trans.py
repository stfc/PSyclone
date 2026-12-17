# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Raise generic PSyIR representing a kernel-layer routine to
PSyclone kernel-layer-specific PSyIR which uses specialised classes.

'''
from typing import Any

from psyclone.domain.common.kernel import Kernel, KernelContainer
from psyclone.domain.gocean.kernel import GOceanKernelMetadata
from psyclone.gocean1p0 import GOKernelSchedule, GOSymbolTable
from psyclone.parse.utils import ParseError
from psyclone.psyGen import Transformation
from psyclone.psyir.nodes import Container
from psyclone.psyir.symbols import SymbolTable
from psyclone.psyir.transformations import TransformationError
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class RaisePSyIR2GOceanKernTrans(Transformation):
    '''Raise a generic PSyIR representation of a kernel-layer routine
    to a PSyclone version with specialised domain-specific nodes and
    symbols. This is currently limited to the specialisation of kernel
    metadata.

    >>> from psyclone.domain.gocean.transformations import \
            RaisePSyIR2GOceanKernTrans
    >>> from psyclone.psyir.frontend.fortran import FortranReader
    >>> CODE = ("""
    ... MODULE example
    ... TYPE, EXTENDS(kernel_type) :: compute_cu
    ...   TYPE(go_arg), DIMENSION(4) :: meta_args = (/         &
    ...     go_arg(GO_WRITE, GO_CU, GO_POINTWISE),             &
    ...     go_arg(GO_READ, GO_CT, GO_STENCIL(000, 011, 000)), &
    ...     go_arg(GO_READ, GO_GRID_AREA_T),                   &
    ...     go_arg(GO_READ, GO_R_SCALAR, GO_POINTWISE)/)
    ...   INTEGER :: ITERATES_OVER = GO_ALL_PTS
    ...   INTEGER :: index_offset = GO_OFFSET_SW
    ... CONTAINS
    ...   PROCEDURE, NOPASS :: code => compute_cu_code
    ... END TYPE compute_cu
    ... contains
    ...   subroutine compute_cu_code()
    ...   end subroutine
    ... end module""")
    >>> fortran_reader = FortranReader()
    >>> kernel_container = fortran_reader.psyir_from_source(CODE)
    >>> trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    >>> trans.apply(kernel_container)

    :param metadata_name: the name of the symbol containing the
        required kernel metadata in language-level PSyIR.

    :raises TransformationError: if the supplied metadata_name is
        invalid.

    '''
    def __init__(self, metadata_name: str) -> None:
        super().__init__()

        try:
            SymbolTable.validate_name(metadata_name)
        except (TypeError, ValueError) as err:
            raise TransformationError(
                f"Error in {self.name} transformation. The "
                f"RaisePSyIR2GOceanKernTrans transformation requires the "
                f"name of the variable containing the metadata to be set to a "
                f"valid value, but found '{metadata_name}'.") from err

        # The name of the PSyIR symbol containing the metadata
        self._metadata_name = metadata_name

        # Pass the parsed kernel to apply without parsing the metadata twice.
        self._cached_kernel: Kernel | None = None

    def validate(
            self, node: Container, options: dict[str, str] | None = None,
            **kwargs: Any,
    ) -> None:
        '''Validate the supplied PSyIR tree.

        :param node: a PSyIR node that is the root of a PSyIR tree.
        :param options: a dictionary with options for transformations.
        :param kwargs: additional transformation options.

        :raises TransformationError: if a file contains zero or multiple
            modules.
        :raises TransformationError: if the metadata symbol is missing
            from module scope.
        :raises TransformationError: if the supplied node is not a Container.
        :raises TransformationError: if the supplied node argument has
            a parent.
        :raises TransformationError: if the kernel metadata cannot be parsed.
        :raises TransformationError: if the Container does not contain the
            routine which implements the kernel.

        '''

        self._cached_kernel = None
        super().validate(node, options=options, **kwargs)
        # TODO #2668: Deprecate options dict.
        if not options:
            self.validate_options(**kwargs)

        if not isinstance(node, Container):
            raise TransformationError(
                f"Error in {self.name} transformation. The supplied node "
                f"should be a Container but found '{type(node).__name__}'.")

        if node.parent:
            raise TransformationError(
                f"Error in {self.name} transformation. The supplied node "
                f"should be the root of a PSyIR tree but this node has a "
                f"parent ({type(node.parent).__name__}).")

        try:
            self._cached_kernel = Kernel.create_from_psyir(
                GOceanKernelMetadata, node, self._metadata_name)
        except ParseError as err:
            raise TransformationError(
                f"Error in {self.name} transformation. Failed to create "
                f"kernel '{self._metadata_name}' from PSyIR. "
                f"Error was:\n{err.value}") from err

    def apply(self, node: Container,
              options: dict[str, str] | None = None,
              **kwargs: Any) -> None:
        '''Raise the supplied language-level GOcean kernel PSyIR to
        GOcean-specific kernel PSyIR. Specialises the kernel container
        to a GOcean-specific subclass, populates this subclass with
        the kernel metadata extracted from the metadata symbol as
        specified in metadata_name and removes the symbol from the
        symbol table.

        :param node: a kernel represented in generic PSyIR.
        :param options: a dictionary with options for transformations.
        :param kwargs: additional transformation options.

        '''
        self.validate(node, options=options, **kwargs)
        kernel = self._cached_kernel
        container = kernel.container

        # Remove the metadata symbol.
        # TODO #898: SymbolTable.remove does not support DataTypeSymbols.
        symbol_table = container.symbol_table
        # pylint: disable=protected-access
        norm_name = symbol_table._normalize(kernel.metadata.name)
        symbol_table._symbols.pop(norm_name)
        # pylint: enable=protected-access

        # Replace the container.
        children = container.pop_all_children()
        gocean_container = KernelContainer.create(
            container.name, kernel.metadata, symbol_table.detach(), children)
        container.replace_with(gocean_container)

        # TODO #288: Validate kernel arguments against metadata.
        routine = kernel.procedures[0]
        gotable = GOSymbolTable.create_from_table(routine.symbol_table)
        gokernsched = GOKernelSchedule(routine.symbol,
                                       symbol_table=gotable.detach())
        for child in routine.pop_all_children():
            gokernsched.addchild(child)
        routine.replace_with(gokernsched)
