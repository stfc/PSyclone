# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Tests for GOcean metadata implementation."""

from dataclasses import FrozenInstanceError

import pytest

from psyclone.domain.common.kernel import Kernel
from psyclone.configuration import Config
from psyclone.domain.gocean.kernel import (
    GOceanArgumentMetadata, GOceanKernelContainer, GOceanFieldArgMetadata,
    GOceanGridPropertyArgMetadata, GOceanKernelMetadata,
    GOceanPointwiseMetadata, GOceanScalarArgMetadata,
    GOceanStencilMetadata)
from psyclone.domain.gocean.transformations import RaisePSyIR2GOceanKernTrans
from psyclone.parse.utils import ParseError
from psyclone.psyir.frontend.fortran import FortranReader
from psyclone.psyir.nodes import Container
from psyclone.psyir.symbols import (
    DataTypeSymbol, ScalarType, StructureType, SymbolTable)


METADATA = """\
type, extends(kernel_type) :: compute_cu
  type(go_arg), dimension(4) :: meta_args = (/ &
    go_arg(go_write, go_cu, go_pointwise), &
    go_arg(go_read, go_ct, go_stencil(000, 011, 000)), &
    go_arg(go_read, go_grid_area_t), &
    go_arg(go_read, go_r_scalar, go_pointwise) /)
  integer :: iterates_over = go_all_pts
  integer :: index_offset = go_offset_sw
contains
  procedure, nopass :: code => compute_cu_code
end type compute_cu
"""

MODULE = f"""\
module dummy
  {METADATA}
contains
  subroutine compute_cu_code()
  end subroutine compute_cu_code
end module dummy
"""


def _expression(source):
    """Create a PSyIR expression for node-level metadata tests."""
    return FortranReader().psyir_from_expression(source)


def _create_metadata(psyir):
    """Create GOcean metadata from the sole declaration in a PSyIR tree."""
    return GOceanKernelMetadata.create_from_psyir(
        GOceanKernelMetadata.find_symbol(psyir)[1])


def test_metadata_from_psyir(fortran_reader):
    """Metadata is extracted from a complete language-level PSyIR tree."""
    root = fortran_reader.psyir_from_source(MODULE)
    kernel = Kernel.create_from_psyir(
        GOceanKernelMetadata, root, "compute_cu")
    metadata = kernel.metadata

    assert metadata.name == "compute_cu"
    assert metadata.procedure_name == "compute_cu_code"
    assert metadata.iterates_over == "go_all_pts"
    assert metadata.index_offset == "go_offset_sw"
    assert isinstance(metadata.meta_args[0], GOceanFieldArgMetadata)
    assert isinstance(
        metadata.meta_args[0].stencil, GOceanPointwiseMetadata)
    assert metadata.meta_args[1].stencil.rows == ("000", "011", "000")
    assert isinstance(metadata.meta_args[2], GOceanGridPropertyArgMetadata)
    assert isinstance(metadata.meta_args[3], GOceanScalarArgMetadata)
    assert kernel.procedures[0].name == "compute_cu_code"
    with pytest.raises(FrozenInstanceError):
        metadata.name = "changed"

    # Metadata lookup remains case-insensitive.
    assert Kernel.create_from_psyir(
        GOceanKernelMetadata, root, "CoMpUtE_Cu").metadata == metadata


def test_gocean_container_create():
    """Preserve direct construction and metadata access for the specialised
    GOcean container.
    """
    metadata = _create_metadata(
        FortranReader().psyir_from_source(
            f"module metadata_mod\n{METADATA}\nend module metadata_mod\n"))
    container = GOceanKernelContainer("name", None)
    assert container.name == "name"
    assert container.metadata is None

    container = GOceanKernelContainer.create(
        "name", metadata, SymbolTable(), [])
    assert container.name == "name"
    assert container.metadata == metadata
    assert container.children == []


def test_metadata_fortran_round_trip(fortran_reader):
    """Generated metadata remains valid Fortran and preserves its values."""
    source = f"module metadata_mod\n{METADATA}\nend module metadata_mod\n"
    metadata = _create_metadata(
        fortran_reader.psyir_from_source(source))
    regenerated_source = (
        "module metadata_mod\n"
        f"{metadata.fortran_string()}"
        "end module metadata_mod\n")
    regenerated = _create_metadata(
        fortran_reader.psyir_from_source(regenerated_source))
    assert regenerated == metadata

    root = fortran_reader.psyir_from_source(MODULE)
    RaisePSyIR2GOceanKernTrans("compute_cu").apply(root)
    assert isinstance(root.children[0], GOceanKernelContainer)
    root.children[0].lower_to_language_level()
    assert isinstance(root.children[0], Container)
    assert root.children[0].symbol_table.lookup("compute_cu")


def test_kernel_path():
    """Test the common kernel-information loading path."""
    Config.get().api = "gocean"
    mdata_code = MODULE
    kernel_metadata = FortranReader().psyir_from_source(mdata_code)
    ktype = Kernel.create_from_psyir(
        GOceanKernelMetadata, kernel_metadata, name="compute_cu").metadata

    assert isinstance(ktype, GOceanKernelMetadata)
    assert ktype.name == "compute_cu"
    assert ktype.algorithm_arg_count == 3


def test_stencil_metadata():
    """Test pointwise and explicit stencils, including invalid inputs."""
    pointwise = GOceanPointwiseMetadata()
    assert pointwise.form == "go_pointwise"
    assert pointwise.fortran_string() == "go_pointwise"

    stencil = GOceanStencilMetadata(("012", "345", "678"))
    assert stencil.form == "go_stencil"
    assert stencil.fortran_string() == "go_stencil(012, 345, 678)"
    for rows, error, message in (
            (("000",), ValueError, (
                r"A GOcean stencil must contain exactly three rows\."
            )),
            (("000", 10, "001"), TypeError, (
                r"GOcean stencil rows must be strings\."
            )),
            (("000", "01x", "001"), ValueError, (
                r"GOcean stencil rows must each contain three integer "
                r"depths but found '01x'\."
            )),
            (("000", "000", "000"), ValueError, (
                r"A zero-sized stencil must use go_pointwise\."
            )),
            (("000", "010", "000"), ValueError, (
                r"A zero-sized stencil must use go_pointwise\."
            ))):
        with pytest.raises(error, match=message):
            GOceanStencilMetadata(rows)


def test_argument_metadata_validation():
    """Test GOcean argument metadata construction and serialisation."""
    field = GOceanFieldArgMetadata("GO_READ", "GO_CU")
    assert isinstance(field.stencil, GOceanPointwiseMetadata)
    assert field.form == "go_pointwise"
    assert field.fortran_string() == (
        "go_arg(go_read, go_cu, go_pointwise)")
    stencil = GOceanStencilMetadata(("000", "011", "000"))
    field = GOceanFieldArgMetadata("go_write", "go_ct", stencil)
    assert field.form == "go_stencil"
    assert field.fortran_string() == (
        "go_arg(go_write, go_ct, go_stencil(000, 011, 000))")
    with pytest.raises(TypeError, match=(
        r"Field stencil must be a GOceanPointwiseMetadata or "
        r"GOceanStencilMetadata object\."
    )):
        GOceanFieldArgMetadata("go_read", "go_cu", "go_pointwise")
    with pytest.raises(TypeError, match=(
        r"Expected field access to be a string but found 'int'\."
    )):
        GOceanFieldArgMetadata(1, "go_cu")
    with pytest.raises(ValueError, match=(
        r"Expected field grid-point type to be one of \[.*\] but found "
        r"'invalid'\."
    )):
        GOceanFieldArgMetadata("go_read", "invalid")

    scalar = GOceanScalarArgMetadata("GO_READ", "GO_R_SCALAR")
    assert scalar.form == "go_pointwise"
    assert scalar.fortran_string() == (
        "go_arg(go_read, go_r_scalar, go_pointwise)")
    grid = GOceanGridPropertyArgMetadata("GO_READ", "GO_GRID_AREA_T")
    assert grid.fortran_string() == "go_arg(go_read, go_grid_area_t)"
    with pytest.raises(ValueError, match=(
        r"Expected grid-property name to be one of \[.*\] but found "
        r"'invalid'\."
    )):
        GOceanGridPropertyArgMetadata("go_read", "invalid")


@pytest.mark.parametrize("access", ["go_write", "go_readwrite"])
def test_grid_property_access_read_only(access):
    """Grid properties reject access modes that would modify them."""
    with pytest.raises(ValueError, match=(
        r"Expected grid-property access to be one of \('go_read',\) but "
        r"found '.*'\."
    )):
        GOceanGridPropertyArgMetadata(access, "go_grid_area_t")


def test_argument_metadata_abstract():
    """The common interface cannot be instantiated directly."""
    with pytest.raises(TypeError, match="abstract"):
        # pylint: disable=abstract-class-instantiated
        GOceanArgumentMetadata()


@pytest.mark.parametrize("argument", [
    GOceanFieldArgMetadata("go_read", "go_cu"),
    GOceanScalarArgMetadata("go_read", "go_r_scalar"),
    GOceanGridPropertyArgMetadata("go_read", "go_grid_area_t"),
])
def test_argument_access_type(argument):
    """Arguments expose their generic access without a descriptor."""
    assert isinstance(argument, GOceanArgumentMetadata)
    assert str(argument.access_type) == "READ"


def test_kernel_metadata_validation():
    """Test top-level metadata normalisation and argument constraints."""
    field = GOceanFieldArgMetadata("go_write", "go_cu")
    metadata = GOceanKernelMetadata(
        "GO_ALL_PTS", "GO_OFFSET_SW", [field], "CODE", "KERNEL")
    assert metadata.iterates_over == "go_all_pts"
    assert metadata.meta_args == (field,)
    assert metadata.procedure_name == "code"
    with pytest.raises(TypeError, match=(
        r"All meta_args entries must be GOcean argument metadata\."
    )):
        GOceanKernelMetadata(
            "go_all_pts", "go_offset_sw", [object()], "code", "kernel")
    with pytest.raises(ParseError, match=(
        r"Kernel kernel does not have any field objects as arguments\. A "
        r"GOcean kernel requires at least one field argument to define its "
        r"iteration space\."
    )):
        GOceanKernelMetadata(
            "go_all_pts", "go_offset_sw",
            [GOceanGridPropertyArgMetadata("go_read", "go_grid_area_t")],
            "code", "kernel")


def test_kernel_metadata_requires_field():
    """At least one field is requiered in each kernel metadata."""
    with pytest.raises(ParseError, match=(
        r"Kernel kernel does not have any field objects as arguments\. A "
        r"GOcean kernel requires at least one field argument to define its "
        r"iteration space\."
    )):
        gp = GOceanGridPropertyArgMetadata("go_read", "go_grid_area_t")
        GOceanKernelMetadata(
            "go_all_pts", "go_offset_sw", [gp], "code", "kernel")


def test_kernel_metadata_common_properties():
    """Test kernel information, counts, lowering and string output."""
    kernel = Kernel.create_from_psyir(
        GOceanKernelMetadata,
        FortranReader().psyir_from_source(MODULE), "compute_cu")
    metadata = kernel.metadata
    assert kernel.procedures[0].name == "compute_cu_code"
    assert isinstance(metadata.meta_args[2], GOceanGridPropertyArgMetadata)
    assert metadata.meta_args[2].name == "go_grid_area_t"
    assert metadata.meta_args[3].datatype == "go_r_scalar"
    assert metadata.algorithm_arg_count == 3
    lowered = metadata.lower_to_psyir()
    assert lowered.name == "compute_cu"
    assert isinstance(lowered.datatype, StructureType)
    assert str(metadata) == (
        "GOcean kernel compute_cu, index-offset = go_offset_sw, "
        "iterates-over = go_all_pts")


def test_create_from_psyir_errors():
    """Test error handling when constructing metadata from a PSyIR symbol."""
    for invalid in ("not a symbol", Container("node")):
        with pytest.raises(TypeError, match=(
            r"Expected a DataTypeSymbol but found '.*'\."
        )):
            GOceanKernelMetadata.create_from_psyir(invalid)
    symbol = DataTypeSymbol("bad", ScalarType.real_type())
    with pytest.raises(TypeError, match=(
        r"Expected kernel metadata to use StructureType but found "
        r"'ScalarType'\."
    )):
        GOceanKernelMetadata.create_from_psyir(symbol)

    declaration = (
        "type, extends(kernel_type) :: bad\n"
        "type(go_arg), dimension(1) :: meta_args = "
        "(/go_arg(invalid, go_cu, go_pointwise)/)\n"
        "integer :: iterates_over = go_all_pts\n"
        "integer :: index_offset = go_offset_sw\n"
        "contains\nprocedure, nopass :: code => bad_code\nend type bad")
    root = FortranReader().psyir_from_source(
        f"module bad_mod\n{declaration}\nend module bad_mod\n")
    bad_symbol = root.walk(Container)[1].symbol_table.lookup("bad")
    assert isinstance(bad_symbol.datatype, StructureType)
    with pytest.raises(ParseError, match=(
        r"Invalid GOcean metadata 'bad': Expected field access to be one of "
        r"\[.*\] but found 'invalid'\."
    )):
        GOceanKernelMetadata.create_from_psyir(bad_symbol)


def test_kernel_missing_routine():
    """Test that the implementation named by metadata must exist."""
    source = MODULE.replace(
        "subroutine compute_cu_code()", "subroutine different_code()").replace(
            "end subroutine compute_cu_code",
            "end subroutine different_code")
    root = FortranReader().psyir_from_source(source)
    with pytest.raises(ParseError, match=(
        r"Kernel subroutine 'compute_cu_code' not found\."
    )):
        Kernel.create_from_psyir(GOceanKernelMetadata, root, "compute_cu")


def test_find_symbol_discovery_errors(fortran_reader):
    """Test invalid metadata discovery from complete PSyIR."""
    no_metadata = fortran_reader.psyir_from_source(
        "module metadata_mod\ninteger :: value\nend module metadata_mod")
    with pytest.raises(ParseError, match=(
        r"GOcean kernel metadata does not exist in PSyIR\."
    )):
        GOceanKernelMetadata.find_symbol(no_metadata)

    two_metadata = fortran_reader.psyir_from_source(
        "module metadata_mod\n" + METADATA + METADATA.replace(
            "compute_cu", "compute_cv") + "\nend module metadata_mod")
    with pytest.raises(ParseError, match=(
        r"GOcean kernel metadata is not unique in PSyIR\."
    )):
        GOceanKernelMetadata.find_symbol(two_metadata)


@pytest.mark.parametrize("expression, error, message", [
    ("1", ParseError, (
        r"Expected a metadata constructor but found 'Literal' in '1'\."
    )),
    ("other(go_read, go_cu, go_pointwise)", ParseError,
     (
         r"Each meta_args entry must use the go_arg constructor\."
     )),
    ("go_arg(go_read)", ParseError, (
        r"Each go_arg constructor must contain two or three arguments but "
        r"found .* in '"
    )),
    ("go_arg(go_read, go_cu, go_pointwise, extra)", ParseError,
     (
         r"Each go_arg constructor must contain two or three arguments but "
         r"found .* in '"
     )),
    ("go_arg(go_read, go_cu, other(000, 011, 000))", ParseError,
     (
         r"A field metadata constructor third argument must be go_pointwise "
         r"or go_stencil but found 'other\(000, 011, 000\)'\."
     )),
    ("go_arg(go_read, go_cu, invalid)", ValueError,
     (
         r"Expected field access form to be one of go_pointwise or "
         r"go_stencil but found 'invalid'\."
     )),
    ("go_arg(go_read, go_r_scalar, invalid)", ValueError,
     (
         r"Expected scalar access form to be one of \[.*\] but found "
         r"'invalid'\."
     )),
    ("go_arg(go_read, invalid, go_pointwise)", ParseError,
     (
         r"Expected the second go_arg entry to identify a field or scalar, "
         r"but found 'invalid' in '"
     )),
])
def test_argument_create_from_psyir_errors(expression, error, message):
    """Test invalid go_arg constructor forms."""
    with pytest.raises(error, match=message):
        GOceanArgumentMetadata.create_from_psyir(_expression(expression))


def test_argument_create_from_psyir_variants():
    """Test parsing grid-property, field, stencil and scalar arguments."""
    cases = [
        ("go_arg(go_read, go_grid_area_t)",
         GOceanGridPropertyArgMetadata),
        ("go_arg(go_read, go_cu, go_pointwise)",
         GOceanFieldArgMetadata),
        ("go_arg(go_read, go_cu, go_stencil(000, 011, 000))",
         GOceanFieldArgMetadata),
        ("go_arg(go_read, go_r_scalar, go_pointwise)",
         GOceanScalarArgMetadata),
    ]
    for expression, expected in cases:
        argument = GOceanArgumentMetadata.create_from_psyir(
            _expression(expression))
        assert isinstance(argument, expected)
        assert expected.create_from_psyir(_expression(expression)) == argument
        assert expected.create_from_psyir(
            _expression(argument.fortran_string())) == argument


@pytest.mark.parametrize("declaration, message", [
    ("type :: bad\nend type bad", (
        r"GOcean kernel metadata must extend kernel_type\."
    )),
    ("type, extends(kernel_type) :: bad\nend type bad",
     (
         r"Missing GOcean metadata component\(s\): \[.*\]\."
     )),
    ("""type, extends(kernel_type) :: bad
      type(go_arg) :: meta_args = go_arg(go_read, go_cu, go_pointwise)
      integer :: iterates_over = go_all_pts
      integer :: index_offset = go_offset_sw
      contains
      procedure, nopass :: code => bad_code
      end type bad""", (
          r"meta_args must be an array constructor\."
      )),
    ("""type, extends(kernel_type) :: bad
      type(go_arg) :: meta_args = (/go_arg(go_read, go_cu, go_pointwise)/)
      integer :: iterates_over = go_all_pts
      integer :: index_offset = go_offset_sw
      contains
      procedure, nopass :: code => bad_code
      end type bad""", (
          r"Metadata component 'meta_args' must be a rank-one array with "
          r"known bounds\."
      )),
    ("type, extends(kernel_type) :: bad\n"
     "type(go_arg), dimension(2) :: meta_args = "
     "(/go_arg(go_read, go_cu, go_pointwise)/)\n"
     "integer :: iterates_over = go_all_pts\n"
     "integer :: index_offset = go_offset_sw\n"
     "contains\n"
     "procedure, nopass :: code => bad_code\nend type bad", (
         r"Metadata component 'meta_args' has extent 2 but its constructor "
         r"contains 1 values\."
     )),
    ("type, extends(kernel_type) :: bad\n"
     "type(go_arg), dimension(1) :: meta_args = "
     "(/go_arg(go_read, go_cu, go_pointwise)/)\n"
     "integer :: iterates_over = go_all_pts\n"
     "integer :: index_offset = go_offset_sw\nend type bad",
     (
         r"GOcean metadata must bind a kernel procedure but bad does not "
         r"have any procedure declarations\."
     )),
])
def test_declaration_errors(declaration, message):
    """Test structural validation of GOcean metadata StructureTypes."""
    root = FortranReader().psyir_from_source(
        f"module bad_mod\n{declaration}\nend module bad_mod\n")
    symbol = root.walk(Container)[1].symbol_table.lookup("bad")
    with pytest.raises(ParseError, match=message):
        GOceanKernelMetadata.create_from_psyir(symbol)


def test_kernel_discovery_errors():
    """Test type, absence and ambiguity errors in metadata discovery."""
    with pytest.raises(TypeError, match=(
        r"Expected PSyIR Node but found 'str'\."
    )):
        Kernel.create_from_psyir(GOceanKernelMetadata, "not psyir")
    reader = FortranReader()
    root = reader.psyir_from_source("module empty\nend module empty")
    with pytest.raises(ParseError, match=(
        r"GOcean kernel metadata does not exist in PSyIR\."
    )):
        Kernel.create_from_psyir(GOceanKernelMetadata, root)
    root = reader.psyir_from_source(
        "module both\n" + METADATA + METADATA.replace(
            "compute_cu", "compute_cv") + "\nend module both")
    with pytest.raises(ParseError, match=(
        r"GOcean kernel metadata is not unique in PSyIR\."
    )):
        Kernel.create_from_psyir(GOceanKernelMetadata, root)
    with pytest.raises(ParseError, match=(
        r"GOcean kernel metadata 'absent' does not exist in "
        r"PSyIR\."
    )):
        Kernel.create_from_psyir(GOceanKernelMetadata, root, "absent")


@pytest.mark.parametrize("metadata_type, expression", [
    (GOceanFieldArgMetadata, "go_arg(go_read, go_r_scalar, go_pointwise)"),
    (GOceanScalarArgMetadata, "go_arg(go_read, go_grid_area_t)"),
    (GOceanGridPropertyArgMetadata, "go_arg(go_read, go_cu, go_pointwise)"),
])
def test_concrete_argument_parser_rejects_wrong_kind(
        metadata_type, expression):
    """A concrete parser must not silently return a different argument kind."""
    with pytest.raises(ParseError, match=(
        rf"Expected {metadata_type.__name__} but found .* in '"
    )):
        metadata_type.create_from_psyir(_expression(expression))


def test_constructor_error_contains_fortran():
    """Constructor diagnostics identify the invalid Fortran expression."""
    node = _expression("other(go_read, go_cu, go_pointwise)")
    original = node.copy()
    with pytest.raises(ParseError, match=(
        r"Each meta_args entry must use the go_arg constructor\. Found: '"
    )) as err:
        GOceanArgumentMetadata.create_from_psyir(node)
    assert f"'{node.debug_string()}'" in str(err.value)
    assert node == original
    assert node.parent is None
