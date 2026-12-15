# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council.
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Tests for common kernel metadata support."""

import pytest

from psyclone.domain.common.kernel import Kernel, KernelContainer, KernelMetadata
from psyclone.domain.gocean.kernel import GOceanKernelMetadata
from psyclone.domain.lfric.kernel import LFRicKernelMetadata
from psyclone.parse.utils import ParseError
from psyclone.psyir.nodes import Container, FileContainer, Literal, Routine
from psyclone.psyir.symbols import ArrayType, DataSymbol, ScalarType

GOCEAN_SOURCE = """
module demo_mod
  type, extends(kernel_type) :: demo_type
    type(go_arg), dimension(1) :: meta_args = (/ &
      go_arg(go_read, go_ct, go_pointwise) /)
    integer :: iterates_over = go_all_pts
    integer :: index_offset = go_offset_ne
  contains
    procedure, nopass :: code => demo_code
  end type demo_type
contains
  subroutine demo_code()
  end subroutine demo_code
end module demo_mod
"""


def _create_gocean_metadata(psyir):
    """Create GOcean metadata from the sole declaration in a PSyIR tree."""
    return GOceanKernelMetadata.create_from_psyir(
        Kernel.find_metadata_symbol(psyir.children[0]))


def test_kernel_container_lifecycle(fortran_reader):
    """Shared construction and lowering preserve tree and symbol ownership."""
    source = fortran_reader.psyir_from_source(GOCEAN_SOURCE)
    metadata = _create_gocean_metadata(source)
    original = source.children[0]
    table = original.symbol_table
    children = original.pop_all_children()
    # Use the source's table without its metadata declaration, as raising does.
    table._symbols.pop("demo_type")
    container = KernelContainer.create(
        original.name, metadata, table, children)
    assert type(container) is KernelContainer
    assert isinstance(container, KernelContainer)
    assert container.metadata is metadata
    assert container.symbol_table is table
    assert table.node is container
    assert all(child.parent is container for child in children)
    root = FileContainer("source")
    root.addchild(container)

    lowered = container.lower_to_language_level()
    assert type(lowered) is Container
    assert root.children[0] is lowered
    assert lowered.name == "demo_mod"
    assert lowered.symbol_table is table
    assert table.node is lowered
    assert all(actual is expected for actual, expected
               in zip(lowered.children, children))
    assert all(child.parent is lowered for child in children)
    assert container.parent is None
    assert not container.children
    metadata_symbol = table.lookup("demo_type")
    assert metadata_symbol.datatype.extends is table.lookup("kernel_type")
    assert GOceanKernelMetadata.create_from_psyir(metadata_symbol) == metadata


def test_metadata_array_noninteger_extent():
    """A noninteger literal bound is diagnosed as invalid metadata."""
    datatype = ArrayType(ScalarType.integer_type(), [
        (Literal("1", ScalarType.integer_type()),
         Literal("2.0", ScalarType.real_type()))])
    component = DataSymbol("meta_args", datatype)
    with pytest.raises(ParseError, match=(
        r"Metadata component 'meta_args' must have a literal "
        r"extent\."
    )) as err:
        KernelMetadata.get_array_values(component)
    assert isinstance(err.value.__cause__, ValueError)


@pytest.mark.parametrize("valid_values", [None, ("gh_read", "gh_write")])
def test_metadata_get_label(valid_values):
    """Labels are normalised through the common static helper."""
    assert KernelMetadata.get_label(
        "GH_READ", "access", valid_values) == "gh_read"


@pytest.mark.parametrize("value", ["2", "bad-name", ""])
def test_metadata_get_label_fortran_name(value):
    """Even an explicitly permitted label must be a valid Fortran name."""
    with pytest.raises(ValueError, match=(
        rf"Invalid Fortran name '{value}' found\."
    )):
        KernelMetadata.get_label(value, "access", (value,))


def test_metadata_get_label_positive_integer():
    """Count labels accept positive integer strings and Fortran names."""
    assert KernelMetadata.get_label("2", "count", ("2",), True) == "2"
    assert KernelMetadata.get_label("N_2", "count", None, True) == "n_2"
    with pytest.raises(ValueError, match=(
        r"Expected count to be one of \('1',\) but found '2'\."
    )):
        KernelMetadata.get_label("2", "count", ("1",), True)
    with pytest.raises(ValueError, match=(
        r"Expected count to be greater than zero\."
    )):
        KernelMetadata.get_label("0", "count", None, True)
    with pytest.raises(ValueError, match=(
        r"Expected count to be a positive integer or a valid Fortran name "
        r"but found '-1'\."
    )):
        KernelMetadata.get_label("-1", "count", None, True)
    with pytest.raises(TypeError, match=(
        r"Expected count to be a string but found 'int'\."
    )):
        KernelMetadata.get_label(2, "count", None, True)


def test_metadata_get_label_invalid():
    """Invalid label types and disallowed values retain clear diagnostics."""
    with pytest.raises(TypeError, match=(
        r"Expected access to be a string but found 'int'\."
    )):
        KernelMetadata.get_label(1, "access")
    with pytest.raises(ValueError, match=(
        r"Expected access to be one of \('gh_read',\) but found 'gh_write'\."
    )):
        KernelMetadata.get_label("GH_WRITE", "access", ("gh_read",))


@pytest.mark.parametrize("node", [None, FileContainer("source")])
def test_find_metadata_symbol_invalid_input(node):
    """Metadata discovery requires a kernel module."""
    with pytest.raises(TypeError, match=(
        rf"Expected a kernel module but found '{type(node).__name__}'\."
    )):
        Kernel.find_metadata_symbol(node)


def test_metadata_symbol_fallback(fortran_reader):
    """An unrelated suffixed type does not hide valid bare metadata."""
    source = GOCEAN_SOURCE.replace("demo_type", "demo").replace(
        "  type, extends(kernel_type) :: demo",
        "  integer :: demo_type\n  type, extends(kernel_type) :: demo")
    root = fortran_reader.psyir_from_source(source)
    kernel = Kernel.create_from_psyir(GOceanKernelMetadata, root)
    assert kernel.metadata.name == "demo"


def test_find_metadata_symbol_naming_convention(fortran_reader):
    """Implicit discovery selects the conventional name among candidates."""
    source = GOCEAN_SOURCE.replace(
        "end type demo_type",
        "end type demo_type\n"
        "type, extends(kernel_type) :: other_type\nend type other_type")
    psyir = fortran_reader.psyir_from_source(source)
    symbol = Kernel.find_metadata_symbol(psyir.children[0])
    assert symbol.name == "demo_type"


def test_find_metadata_symbol_prefers_type_suffix(fortran_reader):
    """The suffixed metadata type takes precedence over the bare name."""
    source = GOCEAN_SOURCE.replace(
        "end type demo_type",
        "end type demo_type\n"
        "type, extends(kernel_type) :: demo\nend type demo")
    psyir = fortran_reader.psyir_from_source(source)
    assert Kernel.find_metadata_symbol(psyir.children[0]).name == "demo_type"


@pytest.mark.parametrize("declaration", [
    "integer :: demo_type",
    "type :: demo_type\nend type demo_type",
    "type, extends(other_type) :: demo_type\nend type demo_type",
])
def test_find_metadata_symbol_invalid_metadata(fortran_reader, declaration):
    """A matching name alone is insufficient to identify kernel metadata."""
    psyir = fortran_reader.psyir_from_source(
        f"module demo_mod\n{declaration}\nend module demo_mod")
    with pytest.raises(ParseError, match=(
        r"Kernel metadata 'demo_type' or 'demo' does not exist"
        r" or does not extend 'kernel_type'\."
    )):
        Kernel.find_metadata_symbol(psyir.children[0])


def test_find_metadata_symbol_module_root(fortran_reader):
    """Discovery accepts a module root."""
    module = fortran_reader.psyir_from_source(GOCEAN_SOURCE).children[0]
    module.detach()
    symbol = Kernel.find_metadata_symbol(module)
    assert symbol.name == "demo_type"


def test_find_metadata_symbol_with_standalone_routine(fortran_reader):
    """Unnamed discovery allows other program units alongside the module."""
    psyir = fortran_reader.psyir_from_source(
        "subroutine helper()\nend subroutine helper\n" + GOCEAN_SOURCE)
    kernel = Kernel.create_from_psyir(GOceanKernelMetadata, psyir)
    assert kernel.container is psyir.children[1]
    assert kernel.metadata.name == "demo_type"


@pytest.mark.parametrize("metadata_name", ["demo_type", "demo"])
def test_kernel_metadata_naming_conventions(fortran_reader, metadata_name):
    """Both supported metadata names are inferred from the module name."""
    source = GOCEAN_SOURCE.replace("demo_type", metadata_name)
    psyir = fortran_reader.psyir_from_source(source)
    psyir.children[0].name = "DeMo_MoD"
    kernel = Kernel.create_from_psyir(GOceanKernelMetadata, psyir)
    assert kernel.metadata.name == metadata_name
    assert kernel.procedure_name == "demo_code"
    assert [routine.name for routine in kernel.procedures] == ["demo_code"]


def test_explicit_metadata_name(fortran_reader):
    """Explicit lookup ignores module naming and retains the source tree."""
    root = fortran_reader.psyir_from_source(
        GOCEAN_SOURCE.replace("demo_mod", "unconventional"))
    kernel = Kernel.create_from_psyir(
        GOceanKernelMetadata, root, metadata_name="DEMO_TYPE")
    assert kernel.psyir is root
    assert kernel.container is root.children[0]
    assert kernel.metadata.name == "demo_type"
    assert kernel.procedures == tuple(root.walk(Routine))


def test_missing_explicit_metadata(fortran_reader):
    """A missing explicit name must not fall back to inferred metadata."""
    root = fortran_reader.psyir_from_source(GOCEAN_SOURCE)
    with pytest.raises(ParseError, match=(
        r"Kernel type 'other' does not exist in module 'demo_mod'\."
    )):
        Kernel.create_from_psyir(
            GOceanKernelMetadata, root, metadata_name="other")


def test_kernel_from_psyir(fortran_reader):
    """The common container extracts metadata and routines from PSyIR."""
    psyir = fortran_reader.psyir_from_source(GOCEAN_SOURCE)
    kernel = Kernel.create_from_psyir(GOceanKernelMetadata, psyir)
    assert kernel.psyir is psyir
    assert kernel.container is psyir.children[0]
    assert kernel.metadata.name == "demo_type"
    assert kernel.procedure_name == "demo_code"
    assert [routine.name for routine in kernel.procedures] == ["demo_code"]

    with pytest.raises(TypeError, match=(
        r"Kernel metadata must implement KernelMetadata but found 'object'\."
    )):
        Kernel(object(), procedure_name="demo_code")
    with pytest.raises(TypeError, match=(
        r"Kernel procedures must be a tuple of Routines\."
    )):
        Kernel(kernel.metadata, procedure_name="demo_code",
               procedures=(object(),))


def test_kernel_procedure_name(fortran_reader):
    """Construction requires an explicit, non-empty procedure name."""
    metadata = _create_gocean_metadata(
        fortran_reader.psyir_from_source(GOCEAN_SOURCE))
    kernel = Kernel(metadata, procedure_name="demo_code")
    assert kernel.procedure_name == "demo_code"
    assert Kernel(metadata, procedure_name="other_code").procedure_name == (
        "other_code")
    with pytest.raises(TypeError, match=(
        "missing 1 required positional argument: 'procedure_name'"
    )):
        Kernel(metadata)
    for value in (None, 123):
        with pytest.raises(TypeError, match=(
            rf"Kernel procedure name must be a string but found "
            rf"{type(value).__name__}\."
        )):
            Kernel(metadata, procedure_name=value)
    with pytest.raises(ValueError, match=(
        r"Kernel procedure name must not be empty\."
    )):
        Kernel(metadata, procedure_name="")


@pytest.mark.parametrize("metadata_type", [None, object])
def test_kernel_unsupported_metadata(metadata_type, fortran_reader):
    """Full kernel assembly requires a supported API metadata class."""
    psyir = fortran_reader.psyir_from_source(GOCEAN_SOURCE)
    with pytest.raises(TypeError, match=(
        r"Expected a KernelMetadata subclass but found '.*'\."
    )):
        Kernel.create_from_psyir(metadata_type, psyir)


@pytest.mark.parametrize("bound", [True, False])
def test_kernel_custom_metadata(fortran_reader, bound):
    """Kernel assembly supports another API through the metadata interface."""
    class CustomMetadata(KernelMetadata):
        """Provide a minimal alternative metadata implementation."""

        @classmethod
        def create_from_psyir(cls, psyir, name=None):
            """Extract the name and optional procedure binding."""
            metadata = cls()
            metadata.name = psyir.name
            if bound:
                metadata.procedure_name = (
                    GOceanKernelMetadata.create_from_psyir(
                        psyir).procedure_name)
            return metadata

        @property
        def algorithm_arg_count(self):
            """Model a kernel with one argument."""
            return 1

        def fortran_string(self):
            """Omit the Fortran declaration for this test."""
            return ""

    metadata = CustomMetadata()
    assert not metadata.procedure_name
    assert Kernel(metadata, procedure_name="explicit_code").procedure_name == (
        "explicit_code")

    source = GOCEAN_SOURCE
    if not bound:
        source = source.replace(
            "  contains\n    procedure, nopass :: code => demo_code\n", "")
        source = source.replace(
            "end type demo_type", "end type demo_type\n"
            "interface generic_code\n"
            "  module procedure demo_code\nend interface generic_code")
    psyir = fortran_reader.psyir_from_source(source)
    kernel = Kernel.create_from_psyir(CustomMetadata, psyir)
    assert isinstance(kernel.metadata, CustomMetadata)
    assert kernel.metadata.name == "demo_type"
    assert kernel.psyir is psyir
    assert kernel.procedure_name == ("demo_code" if bound else "generic_code")
    assert kernel.procedures == tuple(psyir.walk(Routine))


@pytest.mark.parametrize("metadata_type, declaration, message", [
    (GOceanKernelMetadata,
     "type(go_arg) :: meta_args(1) = (/ other(go_read, go_ct, go_pointwise) /)"
     "\ninteger :: iterates_over = go_all_pts"
     "\ninteger :: index_offset = go_offset_ne",
     r"Each meta_args entry must use the go_arg constructor\. Found: '"),
    (LFRicKernelMetadata,
     "type(arg_type) :: meta_args(1) = "
     "(/ arg_type(gh_field, gh_real, gh_write, wchi) /)",
     r"arg_type\(gh_field, gh_real, gh_write, wchi\) specifies writing "
     r"to the read-only function space 'wchi'\."),
])
def test_metadata_error_kernel_name(
        fortran_reader, metadata_type, declaration, message):
    """Nested metadata errors retain the declaration name and their cause."""
    root = fortran_reader.psyir_from_source(
        f"module test_mod\n"
        f"type, extends(kernel_type) :: named_type\n"
        f"{declaration}\nend type\nend module")
    symbol = root.children[0].symbol_table.lookup("named_type")
    with pytest.raises(ParseError, match=(
        rf"(?:In(?: kernel)?|Kernel) 'named_type': {message}"
    )) as err:
        metadata_type.create_from_psyir(symbol)
    assert isinstance(err.value.__cause__, ParseError)
    assert str(err.value).count("Parse Error:") == 1
