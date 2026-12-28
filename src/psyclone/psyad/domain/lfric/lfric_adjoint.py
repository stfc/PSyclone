# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''
Module containing LFRic-specific functionality for the generation of
adjoint code.

'''

from __future__ import annotations

import logging
from dataclasses import replace

# pylint: disable=too-many-locals
from typing import TYPE_CHECKING

from psyclone.domain.common.kernel import KernelContainer
from psyclone.domain.lfric import ArgIndexToMetadataIndex, LFRicConstants
from psyclone.domain.lfric.kernel import (
    ColumnwiseOperatorArgMetadata,
    FieldArgMetadata,
    FieldVectorArgMetadata,
    LFRicKernelMetadata,
    OperatorArgMetadata,
    ScalarArgMetadata,
)
from psyclone.domain.lfric.kernel.metadata import defer_adjoint_access_validation
from psyclone.domain.lfric.utils import find_container
from psyclone.errors import GenerationError, InternalError
from psyclone.psyad import AdjointVisitor
from psyclone.psyad.domain.common import create_adjoint_name
from psyclone.psyir.nodes import Node, Routine
from psyclone.psyir.symbols import ContainerSymbol, StructureType
from psyclone.psyir.symbols.symbol import (
    ArgumentInterface,
    ImportInterface,
    UnresolvedInterface,
)

if TYPE_CHECKING:
    from psyclone.domain.lfric.kernel.metadata import LFRicArgumentMetadata
    from psyclone.psyir.symbols import DataSymbol


def generate_lfric_adjoint(
    tl_psyir: Node,
    active_variables: list[str]
) -> Node:
    '''Takes an LFRic tangent-linear kernel represented in language-level PSyIR
    and returns its adjoint represented in language-level PSyIR.

    :param tl_psyir: language-level PSyIR containing the LFRic
        tangent-linear kernel.
    :param active_variables: names of the active variables.

    :returns: language-level PSyIR containing the adjoint of the
        supplied tangent-linear kernel. Writable stencils and scalar
        reductions are represented in its metadata but require manual
        implementation before use with LFRic.

    :raises InternalError: if the PSyIR does not contain any kernel metadata.
    :raises InternalError: if the PSyIR does not contain any Routines.

    '''
    logger = logging.getLogger(__name__)

    # Find the name of the symbol containing the metadata for the tangent-
    # linear kernel.
    tl_container = find_container(tl_psyir)
    for sym in tl_container.symbol_table.datatypesymbols:
        if (isinstance(sym.datatype, StructureType) and
                sym.datatype.extends and
                sym.datatype.extends.name.lower() == "kernel_type"):
            tl_metadata_name = sym.name
            break
    else:
        raise InternalError("The supplied PSyIR does not contain any kernel "
                            "metadata")

    # Translate from TL to AD
    logger.debug("Translating from TL to AD.")
    adjoint_visitor = AdjointVisitor(active_variables)
    ad_psyir = adjoint_visitor(tl_psyir)

    # Re-name the Container for the adjoint code if there is a name
    # clash. Use the symbol table for the existing TL code so that we
    # don't accidentally clash with e.g. the name of the kernel
    # routine.
    ad_container = find_container(ad_psyir)
    ad_container.name = ad_container.symbol_table.next_available_name(
        create_adjoint_name(ad_container.name))

    routines = ad_psyir.walk(Routine)
    if not routines:
        raise InternalError("The supplied PSyIR does not contain any "
                            "routines.")

    # TODO issue #1800 if there are multiple
    # modules/subroutines/program implementations in the file then
    # raise an exception unless a particular name is specified (by
    # e.g. command line -kernel_name=xyz. The name can be for a routine
    # or an interface.)

    # Until we can query the kernel metadata to see whether it points
    # to a kernel or an interface (issue #3546), we simply assume that we
    # should allow multiple routines as they imply an interface. We
    # further assume that the implementation of the routines in the
    # interface use the same variable names which allows us to
    # continue to use a single command line list of active
    # variables. This is the case for the implementations we care
    # about but in general may not be the case. Issue #1595 should
    # help fix this problem as it would only be arguments that would
    # need to have the same names.

    ctr_table = ad_container.symbol_table

    # Re-name the routines that we've adjointed.
    for routine in routines:
        adj_kernel_name = create_adjoint_name(routine.name, table=ctr_table)
        # Renaming the routines updates the symbol names
        routine.name = adj_kernel_name

        logger.debug("AD LFRic kernel will be named '%s'", routine.name)

    # Find the argument symbols. These will be used to determine the
    # metadata index of a particular symbol.
    arg_symbols = ad_container.children[0].symbol_table.argument_list

    # Adjoint generation processes all routines, even when there is no
    # unique generic interface from which to resolve a kernel implementation.
    metadata = LFRicKernelMetadata.create_from_psyir(
        ctr_table.lookup(tl_metadata_name))
    # TODO #898: SymbolTable.remove does not support DataTypeSymbols.
    # pylint: disable=protected-access
    ctr_table._symbols.pop(ctr_table._normalize(metadata.name))
    # pylint: enable=protected-access
    children = ad_container.pop_all_children()
    kernel_container = KernelContainer.create(
        ad_container.name, metadata, ctr_table.detach(), children)
    ad_container.replace_with(kernel_container)
    ad_container = kernel_container

    # Change the metadata name and procedure names
    metadata = replace(
        metadata, name=create_adjoint_name(metadata.name))
    if metadata.procedure_name:
        metadata = replace(
            metadata,
            procedure_name=create_adjoint_name(metadata.procedure_name))
    else:
        # Issue #3546. We are not yet able to to raise multi-precision
        # metadata to LFRic-specific metadata, so return without
        # making any further modifications.
        # pylint: disable=protected-access
        ad_container._metadata = metadata
        # pylint: enable=protected-access
        return ad_psyir

    # Accumulate all access changes before constructing new kernel metadata.
    # Individual changes can temporarily violate a whole-kernel constraint
    # even though the complete set of changes is valid.
    meta_args = metadata.meta_args
    for var_name in active_variables:
        access, meta_args = _update_access_metadata(
            var_name, arg_symbols, metadata, meta_args)
        if access:
            # Add in any new access symbols.
            _check_or_add_access_symbol(ad_container, access)
    with defer_adjoint_access_validation():
        metadata = replace(metadata, meta_args=meta_args)
    # LFRic metadata is immutable, so publish the accumulated replacement.
    # pylint: disable=protected-access
    ad_container._metadata = metadata
    # pylint: enable=protected-access
    return ad_psyir


# pylint: disable=too-many-branches
def _update_access_metadata(
        var_name: str,
        arg_symbols: list[DataSymbol],
        metadata: LFRicKernelMetadata,
        meta_args: tuple[LFRicArgumentMetadata, ...] | None = None,
) -> tuple[str | None, tuple[LFRicArgumentMetadata, ...]]:
    '''If the access metadata for the variable var_name is incorrect then
    update it.

    :param var_name: the name of the active variable whose
        metadata we are going to update if required.
    :param arg_symbols: a list containing all of the argument symbols
        that are passed into the associated kernel.
    :param metadata: the LFRic metadata.
    :param meta_args: argument metadata containing any preceding updates, or
        ``None`` to use the arguments from ``metadata``.

    :returns: the access metadata (or None if the active variable is not
        passed by argument) and the argument metadata containing any update.
        Writable stencils and scalar reductions are permitted in this
        generated metadata, even though LFRic does not yet support them.

    :raises GenerationError: if the argument position does not match
        the metadata.
    :raises InternalError: if an unexpected metadata type is found.
    :raises InternalError: if an unexpected access type is found.

    '''
    arguments = metadata.meta_args if meta_args is None else meta_args

    # Determine the order of the kernel arguments from the
    # metadata. This is needed to find the metadata associated with
    # the specified active variable.
    meta_arg_index_from_arg_index = ArgIndexToMetadataIndex.mapping(metadata)

    # Determine whether this active variable is passed by argument.
    found_symbol = None
    for arg_symbol in arg_symbols:
        if arg_symbol.name.lower() == var_name.lower():
            found_symbol = arg_symbol
            break
    else:
        # No, the active variable is not passed by argument.
        return None, arguments

    arg_index = arg_symbols.index(found_symbol)
    try:
        meta_arg_index = meta_arg_index_from_arg_index[arg_index]
    except KeyError as exc:
        raise GenerationError(
            f"The position in the kernel subroutine argument list "
            f"'{arg_index}' of the active variable '{found_symbol.name}' "
            f"does not match any of the positions expected by the kernel "
            f"argument ('meta_arg') metadata descriptions. The expected "
            f"mapping of kernel subroutine argument positions to kernel "
            f"meta_arg positions is '{meta_arg_index_from_arg_index}'. "
            f"The most likely reason for this is that the kernel subroutine "
            f"argument list does not conform to the LFRic rules - perhaps "
            f"it is a PSyKAl-lite kernel?") from exc
    meta_arg = arguments[meta_arg_index]

    # Determine the intent of this variable from its declaration
    # and update the metadata appropriately.
    var_access = found_symbol.interface.access
    const = LFRicConstants()
    access = None
    if var_access == ArgumentInterface.Access.READWRITE:
        # pylint: disable=unidiomatic-typecheck
        if type(meta_arg) is ScalarArgMetadata:
            access = "gh_reduction"
        elif type(meta_arg) in [
                OperatorArgMetadata, ColumnwiseOperatorArgMetadata]:
            access = "gh_readwrite"
        elif type(meta_arg) in [
                FieldArgMetadata, FieldVectorArgMetadata] and (
                    meta_arg.function_space in
                    const.VALID_DISCONTINUOUS_NAMES):
            access = "gh_readwrite"
        elif type(meta_arg) in [FieldArgMetadata, FieldVectorArgMetadata]:
            access = "gh_inc"
        else:
            raise InternalError(
                f"Found unexpected meta arg class "
                f"'{type(meta_arg).__name__}'.")
    elif var_access == ArgumentInterface.Access.WRITE:
        access = "gh_write"
    elif var_access == ArgumentInterface.Access.READ:
        access = "gh_read"
    else:
        raise InternalError(
            f"Found unexpected access '{var_access}' for "
            f"'{found_symbol.name}'.")
    with defer_adjoint_access_validation():
        # meta_arg is immutable, create a replacement with the intended change
        replacement = replace(meta_arg, access=access)
    arguments = (
        arguments[:meta_arg_index]
        + (replacement,)
        + arguments[meta_arg_index + 1:]
    )
    return access, arguments


def _check_or_add_access_symbol(container, access):
    '''Check whether the LFRic access metadata name (e.g. 'gh_write')
    provided in argument 'access' is already declared in the symbol
    table and if not add it.

    :param container: the adjoint PSyIR.
    :type container: :py:class:`psyclone.psyir.nodes.Container`
    :param str access: the access metadata.

    '''
    kernel = container.children[0]
    symbol_table = kernel.symbol_table
    arg_mod_symbol = symbol_table.find_or_create(
        "argument_mod", symbol_type=ContainerSymbol)
    try:
        argument_mod_symbol = symbol_table.lookup(access)
        if isinstance(argument_mod_symbol.interface, UnresolvedInterface):
            argument_mod_symbol.interface = ImportInterface(arg_mod_symbol)
        if not isinstance(argument_mod_symbol.interface, ImportInterface):
            raise GenerationError(
                f"The existing symbol '{access}' is not imported from a use "
                "statement.")
        if not (argument_mod_symbol.interface.container_symbol.name.lower()
                == "argument_mod"):
            raise GenerationError(
                f"The existing symbol '{access}' is imported from "
                f"'{argument_mod_symbol.interface.container_symbol.name}' but "
                f"should be imported from 'argument_mod'.")
    except KeyError:
        symbol_table = arg_mod_symbol.find_symbol_table(kernel)
        symbol_table.new_symbol(
            root_name=access, interface=ImportInterface(arg_mod_symbol))
