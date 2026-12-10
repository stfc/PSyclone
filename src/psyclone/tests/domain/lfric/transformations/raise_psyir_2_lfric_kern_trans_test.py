# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''pytest tests for the RaisePSyIR2LFRicKernTrans transformation. This
transformation raises generic PSyIR representing a kernel-layer
routine to LFRic kernel-layer-specific PSyIR which uses specialised
classes.

'''
import pytest

from psyclone.domain.gocean.transformations import (
    raise_psyir_2_gocean_kern_trans as gocean_kern_trans,
)
from psyclone.domain.lfric.kernel.psyir import LFRicKernelContainer
from psyclone.domain.lfric.transformations import (
    RaisePSyIR2LFRicKernTrans,
)
from psyclone.psyir.nodes import Container, FileContainer, Routine
from psyclone.psyir.symbols import DataTypeSymbol, SymbolTable
from psyclone.psyir.transformations import TransformationError

METADATA = (
    "type, extends(kernel_type) :: testkern_type\n"
    "   type(arg_type), dimension(1) :: meta_args =  (/     &\n"
    "           arg_type(gh_field,    gh_real, gh_inc,  w1) &\n"
    "         /)\n"
    "   integer :: operates_on = cell_column\n"
    " contains\n"
    "   procedure, nopass :: code => testkern_code\n"
    "end type testkern_type\n")


PROGRAM = (
    f"module dummy\n"
    f"{METADATA}"
    f"contains\n"
    f"  subroutine compute_cu_code()\n"
    f"  end subroutine compute_cu_code\n"
    f"end module dummy\n")


METADATA_MULTI = (
    "type, extends(kernel_type) :: testkern_type\n"
    "   type(arg_type), dimension(1) :: meta_args =  (/     &\n"
    "           arg_type(gh_field,    gh_real, gh_inc,  w1) &\n"
    "         /)\n"
    "   integer :: operates_on = cell_column\n"
    "end type testkern_type\n")


PROGRAM_MULTI = (
    f"module dummy\n"
    f"{METADATA_MULTI}"
    f"public :: testkern_code\n"
    f"interface testkern_code\n"
    f"module procedure  &\n"
    f"  testkern_code_r_single, &\n"
    f"  testkern_code_r_double\n"
    f"end interface\n"
    f"contains\n"
    f"  subroutine testkern_code_r_single()\n"
    f"  end subroutine testkern_code_r_single\n"
    f"  subroutine testkern_code_r_double()\n"
    f"  end subroutine testkern_code_r_double\n"
    f"end module dummy\n")


# find_symbol function

def test_find_symbol(fortran_reader):
    '''Test that the PSyIR tree walk to find the metadata symbol works if
    multiple symbol tables need to be searched before finding the
    correct one.

    '''
    my_program = (f"module dummy\n"
                  f"contains\n"
                  f"subroutine dummy1()\n"
                  f"end subroutine\n"
                  f"  subroutine dummy2()\n"
                  f"{METADATA}"
                  f"  end subroutine\n"
                  f"end module\n")
    kernel_psyir = fortran_reader.psyir_from_source(my_program)
    symbol, node = gocean_kern_trans.find_symbol(kernel_psyir, "testkern_type")
    assert isinstance(symbol, DataTypeSymbol)
    assert symbol.name == "testkern_type"
    assert isinstance(node, Routine)
    assert node.name == "dummy2"
    symbol, node = gocean_kern_trans.find_symbol(kernel_psyir, "not_here")
    assert symbol is None
    assert node is None


def test_kerntrans_init():
    '''Test that an instance of RaisePSyIR2LFRicKernTrans can be
    successfully created.

    '''
    kern_trans = RaisePSyIR2LFRicKernTrans()
    assert isinstance(kern_trans, RaisePSyIR2LFRicKernTrans)


def test_validate_nosymbol(fortran_reader):
    '''Test that the validate method raises an exception if the
    metadata_name property does not correspond to a symbol in the
    supplied PSyIR.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir, {"metadata_name": "does_not_exist"})
    assert ("The metadata name 'does_not_exist' provided to the "
            "transformation does not correspond to a symbol in the "
            "supplied PSyIR." in str(info.value))


def test_validate_container1(fortran_reader):
    '''Test that the validate method raises the expected exceptions if the
    metadata symbol does not reside within a Container node or resides
    within a FileContainer node.

    '''
    code = (
        f"subroutine test\n"
        f"{METADATA}\n"
        f"end subroutine test\n")
    kernel_psyir = fortran_reader.psyir_from_source(code)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir, {"metadata_name": "testkern_type"})
    assert ("The Container in which the metadata symbol resides is a "
            "FileContainer, but should be a generic Container."
            in str(info.value))


def test_validate_keyerror(fortran_reader):
    '''Test that the PSyIR tree walk to find the metadata symbol works if
    multiple symbol tables need to be searched before finding the
    correct one.

    '''
    my_program = (f"module dummy\n"
                  f"contains\n"
                  f"subroutine dummy1()\n"
                  f"end subroutine\n"
                  f"  subroutine dummy2()\n"
                  f"{METADATA}"
                  f"  end subroutine\n"
                  f"end module\n")
    kernel_psyir = fortran_reader.psyir_from_source(my_program)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    kern_trans.validate(kernel_psyir, {"metadata_name": "testkern_type"})


def test_validate_container2(fortran_reader):
    '''Test that the validate method raises the expected exception if the
    supplied node is not a Container node.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    routine = kernel_psyir.children[0].children[0]
    routine.detach()
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(routine, {"metadata_name": "testkern_type"})
    assert ("Error in RaisePSyIR2LFRicKernTrans transformation. The "
            "supplied node should be a Container but found 'Routine'."
            in str(info.value))


def test_validate_parent(fortran_reader):
    '''Test that the validate method raises the expected exception if the
    supplied node has a parent.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    _ = FileContainer.create("test", SymbolTable(), [kernel_psyir])
    kern_trans = RaisePSyIR2LFRicKernTrans()
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir, {"metadata_name": "testkern_type"})
    assert ("Error in RaisePSyIR2LFRicKernTrans transformation. The "
            "supplied node should be the root of a PSyIR tree but this node "
            "has a parent (FileContainer)." in str(info.value))


def test_validate_metadata_name(fortran_reader):
    '''Test that the validate method raises the expected exception if the
    options argument does not provide the expected metadata lookup
    name ('metadata_name').

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    # Incorrect name (causes KeyError internally).
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir, {"invalid": "testkern_type"})
    assert ("Transformation Error: Error in RaisePSyIR2LFRicKernTrans "
            "transformation. This transformation requires the name of the "
            "variable containing the metadata to be provided in the options "
            "argument with lookup name 'metadata_name', but found "
            "'['invalid']'." in str(info.value))
    # No name provided, so options defaults to None (causes TypeError
    # internally).
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir)
    assert ("Transformation Error: Error in RaisePSyIR2LFRicKernTrans "
            "transformation. This transformation requires the name of the "
            "variable containing the metadata to be provided in the options "
            "argument with lookup name 'metadata_name', but found '[]'."
            in str(info.value))


def test_validate_medatata():
    '''Test that the validate method raises the expected exception if the
    supplied metadata has an invalid value.

    '''
    transformation = RaisePSyIR2LFRicKernTrans()
    with pytest.raises(TransformationError) as info:
        transformation.validate(
            Container("container"), {"metadata_name": ""})
    assert ("This transformation requires the name of the variable "
            "containing the metadata to be set to a valid Fortran "
            "name, but found ''." in str(info.value))
    with pytest.raises(TransformationError) as info:
        transformation.validate(
            Container("container"), {"metadata_name": "1dummy"})
    assert ("Error in RaisePSyIR2LFRicKernTrans transformation. This "
            "transformation requires the name of the variable containing "
            "the metadata to be set to a valid Fortran name, but found "
            "'1dummy'." in str(info.value))


def test_validate_ok(fortran_reader):
    '''Test that the validate method accepts valid psyir.'''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    kern_trans.validate(kernel_psyir, {"metadata_name": "testkern_type"})


def test_validate_multi_ok(fortran_reader):
    '''Test that the validate method accepts valid psyir for a
    multi-precision kernel.'''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM_MULTI)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    kern_trans.validate(kernel_psyir, {"metadata_name": "testkern_type"})


def test_apply_validate(fortran_reader, monkeypatch):
    '''Test that the validate method is called from the apply method. This
    is done by monkeypatching the validate method.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2LFRicKernTrans()

    def dummy(_, options=None):
        '''Dummy method used to check that the validate method is called from
        the apply method.

        '''
        raise RuntimeError("dummy called")

    monkeypatch.setattr(kern_trans, "validate", dummy)
    with pytest.raises(RuntimeError) as info:
        kern_trans.apply(kernel_psyir, {"metadata_name": "testkern_type"})
    assert "dummy called" in str(info.value)


def test_apply_ok(fortran_reader):
    '''Test that the apply method specialises the expected container node,
    adding the required metadata and removes the original psyir
    symbol.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    container = kernel_psyir.children[0]
    assert isinstance(container, Container)
    assert not isinstance(container, LFRicKernelContainer)
    # The symbol should exist
    _ = container.symbol_table.lookup("testkern_type")
    kern_trans.apply(kernel_psyir, {"metadata_name": "testkern_type"})
    container = kernel_psyir.children[0]
    # The symbol should be removed
    with pytest.raises(KeyError):
        _ = container.symbol_table.lookup("testkern_type")
    # The container should now be an LFRicKernelContainer
    assert isinstance(container, LFRicKernelContainer)
    # and should contain the metadata
    expected = (
        "TYPE, PUBLIC, EXTENDS(kernel_type) :: testkern_type\n"
        "  type(ARG_TYPE) :: META_ARGS(1) = (/ &\n"
        "    arg_type(gh_field, gh_real, gh_inc, w1)/)\n"
        "  INTEGER :: OPERATES_ON = cell_column\n"
        "  CONTAINS\n"
        "    PROCEDURE, NOPASS :: testkern_code\n"
        "END TYPE testkern_type\n")
    assert container.metadata.fortran_string() == expected


def test_apply_multi_ok(fortran_reader):
    '''Test that the apply method specialises the expected container node,
    adding the required metadata and removes the original psyir
    symbol for multi-precision kernels.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM_MULTI)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    container = kernel_psyir.children[0]
    assert isinstance(container, Container)
    assert not isinstance(container, LFRicKernelContainer)
    # The symbol should exist
    _ = container.symbol_table.lookup("testkern_type")
    kern_trans.apply(kernel_psyir, {"metadata_name": "testkern_type"})
    container = kernel_psyir.children[0]
    # The symbol should be removed
    with pytest.raises(KeyError):
        _ = container.symbol_table.lookup("testkern_type")
    # The container should now be an LFRicKernelContainer
    assert isinstance(container, LFRicKernelContainer)
    # and should contain the metadata
    expected = (
        "TYPE, PUBLIC, EXTENDS(kernel_type) :: testkern_type\n"
        "  type(ARG_TYPE) :: META_ARGS(1) = (/ &\n"
        "    arg_type(gh_field, gh_real, gh_inc, w1)/)\n"
        "  INTEGER :: OPERATES_ON = cell_column\n"
        "END TYPE testkern_type\n")
    assert container.metadata.fortran_string() == expected
