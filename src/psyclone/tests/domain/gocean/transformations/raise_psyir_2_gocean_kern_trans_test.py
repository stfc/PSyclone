# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''pytest tests for the the gocean kern_trans transformation. This
transformation raises generic PSyIR representing a kernel-layer
routine to PSyclone kernel-layer-specific PSyIR which uses specialised
classes.

'''
import pytest

from psyclone.domain.common.kernel import Kernel, KernelContainer
from psyclone.domain.gocean.kernel import GOceanKernelMetadata
from psyclone.domain.gocean.transformations import RaisePSyIR2GOceanKernTrans
from psyclone.psyir.nodes import Container, FileContainer
from psyclone.psyir.symbols import SymbolTable
from psyclone.psyir.transformations import TransformationError

METADATA = ("TYPE, EXTENDS(kernel_type) :: compute_cu\n"
            "  TYPE(go_arg), DIMENSION(4) :: meta_args = (/ &\n"
            "go_arg(GO_WRITE, GO_CU, GO_POINTWISE), &\n"
            "go_arg(GO_READ, GO_CT, GO_STENCIL(000, 011, 000)), &\n"
            "go_arg(GO_READ, GO_GRID_AREA_T), &\n"
            "go_arg(GO_READ, GO_R_SCALAR, GO_POINTWISE)/)\n"
            "  INTEGER :: ITERATES_OVER = GO_ALL_PTS\n"
            "  INTEGER :: INDEX_OFFSET = GO_OFFSET_SW\n"
            "  CONTAINS\n"
            "    PROCEDURE, NOPASS :: code => compute_cu_code\n"
            "END TYPE compute_cu\n")

PROGRAM = (
    f"module compute_cu_mod\n"
    f"{METADATA}"
    f"contains\n"
    f"  subroutine compute_cu_code()\n"
    f"  end subroutine compute_cu_code\n"
    f"end module compute_cu_mod\n")


def test_kerntrans_init():
    '''Test that an instance of RaisePSyIR2GOceanKernTrans can be
    successfully created and raises the expected exception if the
    supplied argument is invalid.

    '''
    kern_trans = RaisePSyIR2GOceanKernTrans("dummy")
    assert isinstance(kern_trans, RaisePSyIR2GOceanKernTrans)
    assert kern_trans._metadata_name == "dummy"
    with pytest.raises(TransformationError) as info:
        _ = RaisePSyIR2GOceanKernTrans("")
    assert ("The RaisePSyIR2GOceanKernTrans transformation requires the "
            "name of the variable containing the metadata to be set to a "
            "valid value, but found ''." in str(info.value))
    with pytest.raises(TransformationError) as info:
        _ = RaisePSyIR2GOceanKernTrans("1dummy")
    assert ("The RaisePSyIR2GOceanKernTrans transformation requires the "
            "name of the variable containing the metadata to be set to a "
            "valid value, but found '1dummy'." in str(info.value))


@pytest.mark.parametrize("source, count", [
    ("subroutine test()\nend subroutine test\n", 0),
    (PROGRAM + "module other_mod\nend module other_mod\n", 2),
])
def test_validate_module_count(fortran_reader, source, count):
    """A file must contain exactly one module for metadata lookup."""
    kernel_psyir = fortran_reader.psyir_from_source(source)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    with pytest.raises(TransformationError, match=(
            f"Expected exactly one module in the supplied PSyIR but found "
            f"{count}")):
        kern_trans.validate(kernel_psyir)


def test_validate_nosymbol(fortran_reader):
    """Report the missing metadata symbol and the module searched."""
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2GOceanKernTrans("does_not_exist")
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir)
    assert ("Metadata symbol 'does_not_exist' was not found at module "
            "scope in 'compute_cu_mod'." in str(info.value))


def test_validate_metadata_in_routine(fortran_reader):
    '''Test that kernel metadata must be declared at module scope.'''
    code = (
        "module compute_cu_mod\n"
        "contains\n"
        "  subroutine test()\n"
        f"{METADATA}\n"
        "  end subroutine test\n"
        "end module compute_cu_mod\n")
    kernel_psyir = fortran_reader.psyir_from_source(code)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir)
    assert isinstance(info.value.__cause__, KeyError)
    assert ("Metadata symbol 'compute_cu' was not found at module "
            "scope in 'compute_cu_mod'." in str(info.value))


def test_validate_iterates_over(fortran_reader):
    '''Test that validate raises the expected exception if iterates_over
    is missing from the metadata.

    '''
    modified_program = PROGRAM.replace(
        "  INTEGER :: ITERATES_OVER = GO_ALL_PTS\n", "")
    kernel_psyir = fortran_reader.psyir_from_source(modified_program)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir)
    err_txt = str(info.value)
    assert ("Failed to create metadata for kernel 'compute_cu' from PSyIR"
            in err_txt)
    assert ("Missing GOcean metadata component(s): ['iterates_over']"
            in err_txt)


def test_validate_container2(fortran_reader):
    '''Test that the validate method raises the expected exception if the
    supplied node is not a Container node.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    routine = kernel_psyir.children[0].children[0]
    routine.detach()
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(routine)
    assert ("Error in RaisePSyIR2GOceanKernTrans transformation. The "
            "supplied node should be a Container but found 'Routine'."
            in str(info.value))


def test_validate_parent(fortran_reader):
    '''Test that the validate method raises the expected exception if the
    supplied node has a parent.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    _ = FileContainer.create("test", SymbolTable(), [kernel_psyir])
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(kernel_psyir)
    assert ("Error in RaisePSyIR2GOceanKernTrans transformation. The "
            "supplied node should be the root of a PSyIR tree but this node "
            "has a parent (FileContainer)." in str(info.value))


def test_validate_missing_routine(fortran_reader):
    '''
    Test that validate() raises the expected error if the Container does not
    have a subroutine that implements the kernel.

    '''
    code = (
        f"module compute_cu_mod\n"
        f"{METADATA}"
        f"contains\n"
        f"  subroutine kern_code()\n"
        f"  end subroutine kern_code\n"
        f"end module compute_cu_mod\n")
    psyir = fortran_reader.psyir_from_source(code)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    with pytest.raises(TransformationError) as info:
        kern_trans.validate(psyir)
    assert ("The Container in which the metadata symbol resides does not "
            "contain the routine that it names as implementing the kernel "
            "('compute_cu_code')" in str(info.value))


def test_validate_ok(fortran_reader):
    '''Test that the validate method accepts valid psyir.'''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    assert kern_trans.validate(kernel_psyir) is None
    assert kern_trans._cached_kernel[0] is kernel_psyir.children[0]

    # Failed validation must discard the previous kernel.
    with pytest.raises(TransformationError, match="should be a Container"):
        kern_trans.validate(None)
    assert kern_trans._cached_kernel is None


def test_apply_validate(fortran_reader, monkeypatch):
    '''Test that the validate method is called from the apply method. This
    is done by monkeypatching the validate method.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")

    def dummy(_, options=None):
        '''Dummy method used to check that the validate method is called from
        the apply method.

        '''
        raise RuntimeError("dummy called")

    monkeypatch.setattr(kern_trans, "validate", dummy)
    with pytest.raises(RuntimeError) as info:
        kern_trans.apply(kernel_psyir)
    assert "dummy called" in str(info.value)


def test_apply_ok(fortran_reader):
    '''Test that the apply method specialises the expected container node,
    adding the required metadata and removes the original psyir
    symbol.

    '''
    kernel_psyir = fortran_reader.psyir_from_source(PROGRAM)
    kern_trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    container = kernel_psyir.children[0]
    assert isinstance(container, Container)
    assert not isinstance(container, KernelContainer)
    # The symbol should exist
    _ = container.symbol_table.lookup("compute_cu")
    kern_trans.apply(kernel_psyir)
    container = kernel_psyir.children[0]
    # The symbol should be removed
    with pytest.raises(KeyError):
        _ = container.symbol_table.lookup("compute_cu")
    # The container should now be a KernelContainer
    assert isinstance(container, KernelContainer)
    # and should contain the metadata
    source = f"module compute_cu_mod\n{METADATA}\nend module compute_cu_mod\n"
    psyir = fortran_reader.psyir_from_source(source)
    expected = GOceanKernelMetadata.create_from_psyir(
        Kernel.find_metadata_symbol(psyir.children[0]))
    assert container.metadata == expected


def test_apply_parses_metadata_once(fortran_reader, monkeypatch):
    """Apply uses the metadata parsed during validation."""
    source = fortran_reader.psyir_from_source(PROGRAM)
    trans = RaisePSyIR2GOceanKernTrans("compute_cu")
    original = GOceanKernelMetadata.create_from_psyir
    parsed = []

    def record_parse(symbol):
        """Record metadata creation for each declaration."""
        parsed.append(original(symbol))
        return parsed[-1]

    monkeypatch.setattr(
        GOceanKernelMetadata, "create_from_psyir", record_parse)
    trans.apply(source)
    assert len(parsed) == 1
    assert source.children[0].metadata is parsed[0]

    # A second call to apply will parse again
    other = fortran_reader.psyir_from_source(PROGRAM)
    trans.apply(other)
    assert len(parsed) == 2
    assert other.children[0].metadata is parsed[1]
