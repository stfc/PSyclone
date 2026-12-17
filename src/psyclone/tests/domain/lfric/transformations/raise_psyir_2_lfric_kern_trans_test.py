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

from psyclone.domain.common.kernel import KernelContainer
from psyclone.domain.lfric.kernel import LFRicKernelMetadata
from psyclone.domain.lfric.transformations.raise_psyir_2_lfric_kern_trans import (
    RaisePSyIR2LFRicKernTrans,
)
from psyclone.psyir.nodes import Container, FileContainer
from psyclone.psyir.symbols import SymbolTable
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
    f"module testkern_mod\n"
    f"{METADATA}"
    f"contains\n"
    f"  subroutine testkern_code()\n"
    f"  end subroutine testkern_code\n"
    f"end module testkern_mod\n")


METADATA_MULTI = (
    "type, extends(kernel_type) :: testkern_type\n"
    "   type(arg_type), dimension(1) :: meta_args =  (/     &\n"
    "           arg_type(gh_field,    gh_real, gh_inc,  w1) &\n"
    "         /)\n"
    "   integer :: operates_on = cell_column\n"
    "end type testkern_type\n")


PROGRAM_MULTI = (
    f"module testkern_mod\n"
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
    f"end module testkern_mod\n")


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
    with pytest.raises(TransformationError, match=(
            "Kernel type 'does_not_exist' does not exist in "
            "module 'testkern_mod'")):
        kern_trans.validate(kernel_psyir, {"metadata_name": "does_not_exist"})


def test_validate_metadata_in_routine(fortran_reader):
    """Kernel metadata must be declared at module scope."""
    code = (
        f"module test_mod\ncontains\nsubroutine test\n"
        f"{METADATA}\n"
        f"end subroutine test\nend module test_mod\n")
    kernel_psyir = fortran_reader.psyir_from_source(code)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    with pytest.raises(TransformationError, match=(
            "Kernel type 'testkern_type' does not exist in module 'test_mod'")):
        kern_trans.validate(kernel_psyir, {"metadata_name": "testkern_type"})


def test_validate_missing_routine(fortran_reader):
    """Reject metadata that names a missing kernel routine."""
    source = PROGRAM.replace("code => testkern_code", "code => missing_code")
    kernel_psyir = fortran_reader.psyir_from_source(source)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    with pytest.raises(TransformationError, match=(
            "Kernel subroutine 'missing_code' not found")):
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
    assert kern_trans.validate(
        kernel_psyir, {"metadata_name": "testkern_type"}) is None
    assert kern_trans._cached_kernel.container is kernel_psyir.children[0]

    # Failed validation must discard the previous kernel.
    with pytest.raises(TransformationError, match="should be a Container"):
        kern_trans.validate(None, {"metadata_name": "testkern_type"})
    assert kern_trans._cached_kernel is None


def test_validate_multi_ok(fortran_reader):
    '''Test that the validate method accepts valid psyir for a
    multi-precision kernel.'''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM_MULTI)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    kern_trans.validate(kernel_psyir, {"metadata_name": "testkern_type"})
    routines = kern_trans._cached_kernel.procedures
    assert [routine.name for routine in routines] == [
        "testkern_code_r_single", "testkern_code_r_double"]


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
    assert not isinstance(container, KernelContainer)
    # The symbol should exist
    _ = container.symbol_table.lookup("testkern_type")
    kern_trans.apply(kernel_psyir, {"metadata_name": "testkern_type"})
    container = kernel_psyir.children[0]
    # The symbol should be removed
    with pytest.raises(KeyError):
        _ = container.symbol_table.lookup("testkern_type")
    # The container should now be a KernelContainer
    assert isinstance(container, KernelContainer)
    # and should contain the metadata
    metadata = container.metadata
    assert metadata.name == "testkern_type"
    assert metadata.procedure_name == "testkern_code"
    assert metadata.operates_on == "cell_column"
    assert len(metadata.meta_args) == 1
    assert metadata.meta_args[0].fortran_string() == (
        "arg_type(gh_field, gh_real, gh_inc, w1)")


def test_apply_multi_ok(fortran_reader):
    '''Test that the apply method specialises the expected container node,
    adding the required metadata and removes the original psyir
    symbol for multi-precision kernels.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM_MULTI)
    kern_trans = RaisePSyIR2LFRicKernTrans()
    container = kernel_psyir.children[0]
    assert isinstance(container, Container)
    assert not isinstance(container, KernelContainer)
    # The symbol should exist
    _ = container.symbol_table.lookup("testkern_type")
    kern_trans.apply(kernel_psyir, {"metadata_name": "testkern_type"})
    container = kernel_psyir.children[0]
    # The symbol should be removed
    with pytest.raises(KeyError):
        _ = container.symbol_table.lookup("testkern_type")
    # The container should now be a KernelContainer
    assert isinstance(container, KernelContainer)
    # and should contain the metadata
    metadata = container.metadata
    assert metadata.name == "testkern_type"
    assert metadata.procedure_name is None
    assert metadata.operates_on == "cell_column"
    assert len(metadata.meta_args) == 1
    assert metadata.meta_args[0].fortran_string() == (
        "arg_type(gh_field, gh_real, gh_inc, w1)")


def test_apply_parses_metadata_once(fortran_reader, monkeypatch):
    """Raising uses the metadata parsed during validation."""
    source = fortran_reader.psyir_from_source(PROGRAM)
    trans = RaisePSyIR2LFRicKernTrans()
    original = LFRicKernelMetadata.create_from_psyir
    parsed = []

    def record_parse(symbol):
        """Record metadata creation for each declaration."""
        parsed.append(original(symbol))
        return parsed[-1]

    monkeypatch.setattr(LFRicKernelMetadata, "create_from_psyir", record_parse)
    trans.apply(source, {"metadata_name": "testkern_type"})
    assert len(parsed) == 1
    assert source.children[0].metadata is parsed[0]

    other = fortran_reader.psyir_from_source(PROGRAM)
    trans.apply(other, {"metadata_name": "testkern_type"})
    assert len(parsed) == 2
    assert other.children[0].metadata is parsed[1]
