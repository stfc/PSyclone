# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Tests for LFRic kernel metadata implementation."""

import re
from contextvars import Context
from dataclasses import FrozenInstanceError

import pytest

from psyclone.configuration import Config
from psyclone.domain.common.kernel import Kernel, KernelContainer
from psyclone.domain.lfric import LFRicConstants
from psyclone.domain.lfric.kernel import (
    ColumnwiseOperatorArgMetadata,
    FieldArgMetadata,
    FieldVectorArgMetadata,
    InterGridArgMetadata,
    InterGridVectorArgMetadata,
    LFRicArgumentMetadata,
    LFRicKernelMetadata,
    MetaFuncsArgMetadata,
    MetaMeshArgMetadata,
    MetaRefElementArgMetadata,
    OperatorArgMetadata,
    ScalarArgMetadata,
    ScalarArrayArgMetadata,
)
from psyclone.domain.lfric.kernel.metadata import defer_adjoint_access_validation
from psyclone.domain.lfric.lfric_kern import LFRicKern
from psyclone.domain.lfric.transformations import RaisePSyIR2LFRicKernTrans
from psyclone.errors import InternalError
from psyclone.parse.utils import ParseError
from psyclone.psyir.frontend.fortran import FortranReader
from psyclone.psyir.nodes import Container
from psyclone.psyir.symbols import DataTypeSymbol, ScalarType, SymbolTable


def test_deferred_adjoint_access_validation():
    """PSyAD can emit unsupported accesses without relaxing other checks."""
    with defer_adjoint_access_validation():
        field = FieldArgMetadata(
            "gh_real", "gh_readwrite", "w3", stencil="cross")
        scalar = ScalarArgMetadata("gh_real", "gh_reduction")
        metadata = LFRicKernelMetadata(
            name="adj_test_type", operates_on="cell_column",
            meta_args=(field, scalar))
        assert "gh_readwrite, w3, stencil(cross)" in metadata.fortran_string()
        assert scalar.fortran_string() == (
            "arg_type(gh_scalar, gh_real, gh_reduction)")
        with pytest.raises(ValueError, match="field access descriptor"):
            FieldArgMetadata("gh_real", "invalid", "w3", stencil="cross")

    with pytest.raises(ParseError, match="must be read-only"):
        FieldArgMetadata("gh_real", "gh_readwrite", "w3", stencil="cross")
    message = (
        "A user-supplied LFRic kernel must not write/update a scalar "
        "argument but kernel 'adj_test_type' does. "
        "Found: 'arg_type(gh_scalar, gh_real, gh_reduction)'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        LFRicKernelMetadata(
            name="adj_test_type", operates_on="cell_column",
            meta_args=(field, scalar))


def test_deferred_adjoint_validation_scope():
    """Nested and exceptional exits restore context-local validation."""
    with pytest.raises(RuntimeError, match="abort adjoint update"):
        with defer_adjoint_access_validation():
            with defer_adjoint_access_validation():
                FieldArgMetadata(
                    "gh_real", "gh_write", "w3", stencil="cross")
            # Exiting the nested scope must not end the outer deferral.
            FieldArgMetadata("gh_real", "gh_write", "w3", stencil="cross")
            with pytest.raises(ParseError, match="must be read-only"):
                Context().run(FieldArgMetadata, "gh_real", "gh_write", "w3",
                              stencil="cross")
            raise RuntimeError("abort adjoint update")
    with pytest.raises(ParseError, match="must be read-only"):
        FieldArgMetadata("gh_real", "gh_write", "w3", stencil="cross")


def _expression(source):
    """Create a PSyIR expression for node-level metadata tests."""
    return FortranReader().psyir_from_expression(source)


def _kernel_metadata(arguments, **kwargs):
    """Create language-level metadata with useful defaults."""
    values = {"operates_on": "cell_column", "meta_args": arguments,
              "procedure_name": "test_code", "name": "test_type"}
    values.update(kwargs)
    return LFRicKernelMetadata(**values)


def test_parse_metadata():
    """Test extraction of representative LFRic metadata from PSyIR."""
    Config.get().api = "lfric"
    mdata_code = '''
module testkern_field_mod
  type, extends(kernel_type) :: testkern_field_type
     type(arg_type), dimension(8) :: meta_args =                  &
          (/ arg_type(gh_scalar, gh_real,    gh_read),            &
             arg_type(gh_field,  gh_real,    gh_readinc, w0),     &
             arg_type(gh_field,  gh_real,    gh_inc,     w1),     &
             arg_type(gh_field*3,gh_integer, gh_read,    w2),     &
             arg_type(gh_field,  gh_integer, gh_write,   wtheta), &
             arg_type(gh_field,  gh_integer, gh_read,    w3),     &
             arg_type(gh_scalar, gh_integer, gh_read),            &
             arg_type(gh_scalar, gh_logical, gh_read)             &
           /)
     type(func_type), dimension(2) :: meta_funcs =  &
          (/ func_type(w1, gh_basis),               &
             func_type(w3, gh_basis, gh_diff_basis) &
           /)
     integer :: operates_on = cell_column
     integer :: gh_shape = gh_quadrature_XYoZ
   contains
     procedure, nopass :: code => testkern_field_code
  end type testkern_field_type
contains
  subroutine testkern_field_code()
  end subroutine testkern_field_code
end module testkern_field_mod
'''
    kernel_metadata = FortranReader().psyir_from_source(mdata_code)
    ktype = Kernel.create_from_psyir(
        LFRicKernelMetadata,
        kernel_metadata).metadata

    assert isinstance(ktype, LFRicKernelMetadata)
    assert ktype.name == "testkern_field_type"
    assert ktype.iterates_over == "cell_column"
    assert ktype.algorithm_arg_count == 8
    assert ktype.eval_shapes == ("gh_quadrature_xyoz",)

    for index, datatype in [(0, "gh_real"), (6, "gh_integer"),
                            (7, "gh_logical")]:
        scalar = ktype.meta_args[index]
        assert scalar == ScalarArgMetadata(datatype, "gh_read")
        assert scalar.label == "gh_scalar"
        assert scalar.fortran_string() == (
            f"arg_type(gh_scalar, {datatype}, gh_read)")

    field = ktype.meta_args[2]
    assert field == FieldArgMetadata("gh_real", "gh_inc", "w1")
    assert field.label == "gh_field"
    assert field.stencil is None
    assert field.nlayers == ""
    assert field.ndata == "1"
    assert field.fortran_string() == "arg_type(gh_field, gh_real, gh_inc, w1)"
    vector = ktype.meta_args[3]
    assert vector == FieldVectorArgMetadata("gh_integer", "gh_read", "w2", "3")
    assert vector.label == "gh_field"
    assert vector.stencil is None
    assert vector.fortran_string() == (
        "arg_type(gh_field*3, gh_integer, gh_read, w2)")
    assert [arg.function_space for arg in ktype.meta_args
            if arg.label == "gh_field" and arg.access != "gh_read"] == [
                "w0", "w1", "wtheta"]

    kernel = LFRicKern()
    kernel.load_meta(ktype)
    assert kernel.name == "testkern_field_code"
    assert kernel.iterates_over == "cell_column"

    # Metadata lookup remains case-insensitive.
    assert Kernel.create_from_psyir(
        LFRicKernelMetadata,
        kernel_metadata).metadata == ktype


def test_lfric_kernel_container(fortran_reader):
    """Preserve construction and lowering of the specialised LFRic kernel
    container.
    """
    metadata = _kernel_metadata(
        (FieldArgMetadata("gh_real", "gh_write", "w0"),))
    container = KernelContainer("name", None)
    assert container.name == "name"
    assert container.metadata is None

    container = KernelContainer.create(
        "name", metadata, SymbolTable(), [])
    assert container.name == "name"
    assert container.metadata == metadata
    assert container.children == []

    source = (
        f"module test_mod\n{metadata.fortran_string()}contains\n"
        "subroutine test_code()\nend subroutine test_code\n"
        "end module test_mod\n")
    root = fortran_reader.psyir_from_source(source)
    RaisePSyIR2LFRicKernTrans().apply(
        root, {"metadata_name": "test_type"})
    assert isinstance(root.children[0], KernelContainer)
    root.children[0].lower_to_language_level()
    assert isinstance(root.children[0], Container)
    assert root.children[0].symbol_table.lookup("test_type")


def test_argument_metadata_classes():
    """Test construction, normalisation and output of argument records."""
    scalar = ScalarArgMetadata("GH_REAL", "GH_READ")
    assert not hasattr(scalar, "function_space_to")
    assert not hasattr(scalar, "function_space_from")
    assert str(scalar) == (
        "ScalarArgMetadata(datatype='gh_real', access='gh_read')")
    assert scalar.fortran_string() == "arg_type(gh_scalar, gh_real, gh_read)"
    with pytest.raises(FrozenInstanceError):
        scalar.access = "gh_write"
    with pytest.raises(ValueError, match=(
        r"Reduction access 'gh_reduction' requires a real scalar "
        r"\('gh_real'\) but found 'gh_integer'\."
    )):
        ScalarArgMetadata("gh_integer", "gh_reduction")
    with pytest.raises(TypeError, match=(
        r"Expected scalar datatype descriptor \(argument 2 of arg_type\) "
        r"to be a string but found 'int'\."
    )):
        ScalarArgMetadata(1, "gh_read")
    with pytest.raises(ValueError, match=(
        r"Expected scalar access descriptor \(argument 3 of arg_type\) "
        r"to be one of \['gh_read', 'gh_reduction'\] but found 'invalid'\."
    )):
        ScalarArgMetadata("gh_real", "invalid")

    array = ScalarArrayArgMetadata("GH_REAL", "GH_READ", 2)
    assert array.fortran_string() == (
        "arg_type(gh_scalar_array, gh_real, gh_read, 2)")
    for ndims in (0, "2"):
        with pytest.raises(ValueError, match=(
            r"The number of scalar-array dimensions must be an integer "
            r"greater than or equal to one\."
        )):
            ScalarArrayArgMetadata("gh_real", "gh_read", ndims)

    field = FieldArgMetadata(
        "GH_REAL", "GH_READ", "W0", stencil="XORY1D", nlayers="NL",
        ndata="2")
    assert field.fortran_string() == (
        "arg_type(gh_field, gh_real, gh_read, w0, stencil(xory1d), "
        "nlayers='nl', ndata='2')")
    assert FieldArgMetadata(
        "gh_real", "gh_write", "w0", nlayers=None).nlayers == ""
    assert FieldArgMetadata(
        "gh_real", "gh_write", "w0", ndata=None).ndata == "1"
    for name, value in (("nlayers", "not a valid name"),
                        ("ndata", "0")):
        message = (
            "Expected nlayers to be a positive integer or a valid Fortran "
            "name but found 'not a valid name'\\."
            if name == "nlayers" else
            "Expected ndata to be greater than zero\\.")
        with pytest.raises(ValueError, match=message):
            FieldArgMetadata(
                "gh_real", "gh_write", "w0", **{name: value})

    vector = FieldVectorArgMetadata(
        "gh_real", "gh_read", "w1", "3", stencil="cross",
        nlayers="nl", ndata="2")
    assert vector.fortran_string() == (
        "arg_type(gh_field*3, gh_real, gh_read, w1, stencil(cross), "
        "nlayers='nl', ndata='2')")
    for length in (None, "bad", "1"):
        with pytest.raises(ValueError, match=(
            r"Vector length must be (?:an integer string but found "
            r"'.*'|greater than one but found '1')\."
        )):
            FieldVectorArgMetadata("gh_real", "gh_read", "w0", length)

    intergrid = InterGridArgMetadata(
        "gh_real", "gh_read", "w0", "GH_COARSE", ndata="2")
    assert intergrid.fortran_string().endswith(
        "ndata='2', mesh_arg=gh_coarse)")
    intergrid_vector = InterGridVectorArgMetadata(
        "gh_real", "gh_read", "w1", "GH_FINE", "2", nlayers="nl")
    assert intergrid_vector.fortran_string().endswith(
        "nlayers='nl', mesh_arg=gh_fine)")
    for length in (None, "bad", "1"):
        with pytest.raises(ValueError, match=(
            r"Vector length must be (?:an integer string but found "
            r"'.*'|greater than one but found '1')\."
        )):
            InterGridVectorArgMetadata(
                "gh_real", "gh_read", "w1", "gh_fine", length)

    operator = OperatorArgMetadata(
        "GH_REAL", "GH_READ", "W0", "W1")
    assert operator.fortran_string() == (
        "arg_type(gh_operator, gh_real, gh_read, w0, w1)")
    cma = ColumnwiseOperatorArgMetadata(
        "gh_real", "gh_write", "w0", "w1")
    assert cma.fortran_string().startswith(
        "arg_type(gh_columnwise_operator,")


@pytest.mark.parametrize("name", ["nlayers", "ndata"])
def test_field_count_labels(name):
    """Field counts accept digit strings and reject Python integers."""
    field = FieldArgMetadata("gh_real", "gh_read", "w0", **{name: "2"})
    assert getattr(field, name) == "2"
    with pytest.raises(TypeError, match=(
        rf"Expected {name} to be a string but found 'int'\."
    )):
        FieldArgMetadata("gh_real", "gh_read", "w0", **{name: 2})


@pytest.mark.parametrize("space", ["w1h", "w1v"])
def test_split_w1_function_spaces(space):
    """Parse and round-trip metadata using the split W1 function spaces."""
    for expression, metadata_type in [
        (f"arg_type(gh_operator, gh_real, gh_read, {space}, {space})",
         LFRicArgumentMetadata),
        (f"func_type({space}, gh_basis, gh_diff_basis)",
         MetaFuncsArgMetadata),
    ]:
        metadata = metadata_type.create_from_psyir(_expression(expression))
        assert metadata.fortran_string() == expression


def test_auxiliary_metadata_classes():
    """Test the meta-functions, reference-element and mesh records."""
    funcs = MetaFuncsArgMetadata("W0", True, True)
    assert funcs.fortran_string() == (
        "func_type(w0, gh_basis, gh_diff_basis)")
    errmsg = ("meta_funcs must be associated with either basis or "
              "differential-basis functions but neither are set")
    for basis, diff in ((False, False),):
        with pytest.raises(ValueError, match=errmsg):
            MetaFuncsArgMetadata("w0", basis, diff)
    with pytest.raises(TypeError, match=(
        r"Basis-function flags must be booleans\."
    )):
        MetaFuncsArgMetadata("w0", 1, False)

    ref = MetaRefElementArgMetadata("NORMALS_TO_HORIZONTAL_FACES")
    assert ref.fortran_string() == (
        "reference_element_data_type(normals_to_horizontal_faces)")
    mesh = MetaMeshArgMetadata("ADJACENT_FACE")
    assert mesh.fortran_string() == "mesh_data_type(adjacent_face)"


def test_language_metadata_validation_and_queries():
    """Test top-level language metadata validation and query helpers."""
    field = FieldArgMetadata("gh_real", "gh_write", "w0")
    operator = OperatorArgMetadata("gh_real", "gh_read", "w0", "w1")
    metadata = _kernel_metadata(
        [field, operator], shapes=["GH_EVALUATOR"],
        evaluator_targets=["W0"],
        meta_funcs=[MetaFuncsArgMetadata("w0", True, False)])
    assert metadata.shapes == ("gh_evaluator",)
    assert metadata.kernel_type == "general-purpose"
    assert metadata.meta_args_get(FieldArgMetadata) == [field]
    assert metadata.meta_args_get([FieldArgMetadata, OperatorArgMetadata]) == [
        field, operator]
    assert metadata.field_meta_args_on_fs(FieldArgMetadata, "w0") == [field]
    assert metadata.field_meta_args_on_fs([FieldArgMetadata], "w1") == []
    assert metadata.operator_meta_args_on_fs(OperatorArgMetadata, "w1") == [
        operator]
    assert metadata.operator_meta_args_on_fs([OperatorArgMetadata], "w2") == []
    for name in ("shapes", "evaluator_targets", "meta_args", "meta_funcs",
                 "meta_ref_element", "meta_mesh"):
        with pytest.raises(TypeError, match=(
            rf"Expected {name} to be a list or tuple\."
        )):
            _kernel_metadata([field], **{name: "invalid"})
    with pytest.raises(TypeError, match=(
        r"Expected LFRicArgumentMetadata in meta_args but found object\."
    )):
        _kernel_metadata([object()])
    with pytest.raises(TypeError, match=(
        r"Expected MetaFuncsArgMetadata in meta_funcs but found object\."
    )):
        _kernel_metadata([], meta_funcs=[object()])
    with pytest.raises(ValueError, match=(
        r"operates_on is required\."
    )):
        LFRicKernelMetadata(name="test_type", meta_args=[field])


def test_language_metadata_kernel_categories():
    """Test identification and invalid combinations of kernel categories."""
    scalar = ScalarArgMetadata("gh_real", "gh_read")
    field = FieldArgMetadata("gh_real", "gh_write", "w3")
    assert _kernel_metadata([field], operates_on="domain").kernel_type == (
        "domain")
    assert _kernel_metadata(
        [scalar, field], operates_on="domain").kernel_type == "domain"
    with pytest.raises(ParseError, match=(
        r"Domain kernels may only contain scalar or field "
        r"arguments, but found: "
    )):
        _kernel_metadata([
            OperatorArgMetadata("gh_real", "gh_read", "w0", "w1")],
            operates_on="domain")
    with pytest.raises(ParseError, match=(
        r"Domain kernels may not request basis functions or mesh "
        r"properties\."
    )):
        _kernel_metadata(
            [field], operates_on="domain",
            meta_funcs=[MetaFuncsArgMetadata("w3", True)])
    with pytest.raises(ParseError, match=(
        r"Domain kernels may not request basis functions or mesh "
        r"properties\."
    )):
        _kernel_metadata(
            [field], operates_on="domain",
            meta_mesh=[MetaMeshArgMetadata("adjacent_face")])
    with pytest.raises(
            ParseError, match=(
                r"Domain kernels only accept fields on discontinuous "
                r"function spaces but found 'w0' in '"
            )):
        _kernel_metadata([
            FieldArgMetadata("gh_real", "gh_write", "w0")],
            operates_on="domain")

    coarse = InterGridArgMetadata(
        "gh_real", "gh_read", "w0", "gh_coarse")
    fine = InterGridVectorArgMetadata(
        "gh_real", "gh_write", "w1", "gh_fine", "2")
    assert _kernel_metadata([coarse, fine]).kernel_type == "inter-grid"
    with pytest.raises(ParseError, match=(
        r"An inter-grid kernel must operate on cell_column\."
    )):
        _kernel_metadata([coarse, fine], operates_on="domain")


def test_language_metadata_access_constraints():
    """User-supplied kernels cannot update a scalar argument."""
    with pytest.raises(ParseError, match=(
        r"A user-supplied LFRic kernel must not write/update a scalar "
        r"argument but kernel 'test_type' does\. "
        r"Found: 'arg_type\(gh_scalar, gh_real, gh_reduction\)'\."
    )):
        _kernel_metadata([
            FieldArgMetadata("gh_real", "gh_read", "w0"),
            ScalarArgMetadata("gh_real", "gh_reduction")])


def test_language_metadata_domain_dof_constraints(monkeypatch):
    """Test restrictions specific to domain and dof kernels."""
    with pytest.raises(ParseError, match=(
        r"Kernels operating on 'dof' may only contain scalar and field "
        r"arguments\."
    )):
        _kernel_metadata([
            OperatorArgMetadata("gh_real", "gh_write", "w0", "w1")],
            operates_on="dof")
    with pytest.raises(ParseError, match=(
        r"Kernels operating on 'dof' may not request evaluator, "
        r"reference-element or mesh data\."
    )):
        _kernel_metadata([
            FieldArgMetadata("gh_real", "gh_write", "w0")],
            operates_on="dof",
            meta_ref_element=[MetaRefElementArgMetadata(
                "normals_to_horizontal_faces")])
    with pytest.raises(ParseError, match=(
        r"All of the arguments to a dof kernel must be on a single "
        r"function space, but found: '\['arg_type\(gh_field, gh_real, "
        r"gh_write, w0\)', 'arg_type\(gh_field, gh_real, gh_read, w1\)'\]'\."
    )):
        _kernel_metadata([
            FieldArgMetadata("gh_real", "gh_write", "w0"),
            FieldArgMetadata("gh_real", "gh_read", "w1")],
            operates_on="dof")

    # Built-ins are separately validated and therefore bypass these checks.
    from psyclone.domain.lfric.lfric_builtins import BUILTIN_MAP
    monkeypatch.setitem(BUILTIN_MAP, "test_type", object())
    assert _kernel_metadata([
        FieldArgMetadata("gh_real", "gh_write", "w0")],
        operates_on="dof").kernel_type == "general-purpose"


@pytest.mark.parametrize("meshes", [
    ["gh_coarse"], ["gh_coarse", "gh_fine", "gh_medium"]])
def test_language_metadata_intergrid_constant_error(monkeypatch, meshes):
    """Inter-grid validation requires exactly two API mesh types."""
    arguments = [
        InterGridArgMetadata(
            "gh_real", "gh_read", "w0", "gh_coarse"),
        InterGridArgMetadata(
            "gh_real", "gh_write", "w1", "gh_fine"),
    ]
    monkeypatch.setattr(LFRicConstants, "VALID_MESH_TYPES", meshes)
    message = (
        f"Inter-grid support requires exactly two mesh types but found "
        f"{len(meshes)}: {meshes}.")
    with pytest.raises(InternalError, match=re.escape(message)):
        _kernel_metadata(arguments)


def test_language_metadata_fortran_output():
    """Test complete Fortran serialisation."""
    metadata = _kernel_metadata(
        [FieldArgMetadata("gh_real", "gh_write", "w0")],
        shapes=["gh_evaluator", "gh_quadrature_xyoz"],
        evaluator_targets=["w0"],
        meta_funcs=[MetaFuncsArgMetadata("w0", True)],
        meta_ref_element=[MetaRefElementArgMetadata(
            "normals_to_horizontal_faces")],
        meta_mesh=[MetaMeshArgMetadata("adjacent_face")])
    output = metadata.fortran_string()
    assert "DIMENSION(2) :: gh_shape" in output
    assert "meta_reference_element" in output
    assert "meta_mesh" in output
    assert "code => test_code" in output

    single_shape = _kernel_metadata(
        [FieldArgMetadata("gh_real", "gh_write", "w0")],
        shapes=["gh_evaluator"],
        meta_funcs=[MetaFuncsArgMetadata("w0", True)],
        procedure_name=None)
    assert "INTEGER :: gh_shape = gh_evaluator" in (
        single_shape.fortran_string())


@pytest.mark.parametrize("attribute, value", [
    ("operates_on", None), ("meta_args", ()),
])
def test_fortran_output_missing_metadata(attribute, value):
    """Serialisation rejects metadata missing required fields."""
    metadata = _kernel_metadata(
        [FieldArgMetadata("gh_real", "gh_write", "w0")])
    # Bypass frozen-dataclass validation to exercise the defensive check.
    object.__setattr__(metadata, attribute, value)
    with pytest.raises(ValueError, match=(
        r"^operates_on and meta_args are required\.$"
    )):
        metadata.fortran_string()


def test_kernel_name_required():
    """A kernel name must be supplied at construction."""
    with pytest.raises(TypeError, match="missing 1 required positional "
                       "argument: 'name'"):
        LFRicKernelMetadata(operates_on="cell_column")


@pytest.mark.parametrize("name", [None, 123, "", "1invalid"])
def test_kernel_name_invalid(name):
    """Reject missing, non-string and invalid Fortran names."""
    if isinstance(name, str):
        error = ValueError
        message = f"Invalid Fortran name '{name}' found."
    else:
        error = TypeError
        message = (f"A name should be a string, but found "
                   f"'{type(name).__name__}'.")
    with pytest.raises(error, match=message):
        _kernel_metadata(
            [FieldArgMetadata("gh_real", "gh_write", "w0")], name=name)


def test_kernel_name_normalised():
    """Store valid kernel names in lower case."""
    metadata = _kernel_metadata(
        [FieldArgMetadata("gh_real", "gh_write", "w0")], name="Test_Type")
    assert metadata.name == "test_type"


@pytest.mark.parametrize("expression, message", [
    ("1", (
        r"Expected a derived type constructor captured as a PSyIR call "
        r"but found 'Literal' in '1'\."
    )),
    ("func_type(w0, gh_basis)", (
        r"Each meta_args entry must use the arg_type constructor, but "
        r"found: 'call func_type\(w0, gh_basis\)\n'\."
    )),
    ("arg_type(gh_scalar_array*3, gh_real, gh_read, 1)",
     r"Vector notation is only supported for 'gh_field' metadata but "
     r"found 'gh_scalar_array' in 'call arg_type\(gh_scalar_array \* 3,"),
    ("arg_type(gh_scalar_array, gh_real, gh_read)",
     (
         r"Scalar-array metadata must have four arguments\."
     )),
    ("arg_type(gh_field, gh_real, gh_read, w0, bad=gh_coarse)",
     (
         r"Unexpected named arg_type metadata argument\(s\): "
         r"\[.*\]\."
     )),
])
def test_argument_create_from_psyir_errors(expression, message):
    """Test invalid forms of the arg_type constructor."""
    with pytest.raises(ParseError, match=message):
        LFRicArgumentMetadata.create_from_psyir(_expression(expression))


def _argument_kernel(*entries, operates_on="cell_column", components=""):
    """Parse a kernel with the supplied arguments and optional components."""
    arguments = ", &\n      ".join(entries)
    source = f"""
module testkern_arg_mod
  type, extends(kernel_type) :: testkern_arg_type
    type(arg_type), dimension({len(entries)}) :: meta_args = (/ &
      {arguments} /)
    {components}
    integer :: operates_on = {operates_on}
  contains
    procedure, nopass :: code => testkern_arg_code
  end type testkern_arg_type
contains
  subroutine testkern_arg_code()
  end subroutine testkern_arg_code
end module testkern_arg_mod
"""
    psyir = FortranReader().psyir_from_source(source)
    return Kernel.create_from_psyir(LFRicKernelMetadata, psyir)


# Fortran constructors shared by the kernel metadata tests.
_CMA_READ = ("arg_type(gh_columnwise_operator, gh_real, gh_read, "
             "any_space_1, any_space_2)")
_CMA_WRITE = ("arg_type(gh_columnwise_operator, gh_real, gh_write, "
              "any_space_1, any_space_2)")
_LMA_READ = "arg_type(gh_operator, gh_real, gh_read, any_space_1, any_space_2)"
_FIELD_READ = "arg_type(gh_field, gh_real, gh_read, any_space_2)"
_FIELD_INC = "arg_type(gh_field, gh_real, gh_inc, any_space_1)"
_SCALAR = "arg_type(gh_scalar, gh_real, gh_read)"


@pytest.mark.parametrize("index, attribute, value", [
    (0, "label", "gh_invalid"),
    (1, "label", "gh_invalid"),
    (1, "function_space", "colours"),
])
def test_parsed_argument_immutability(index, attribute, value):
    """Parsed scalar and field arguments cannot be modified in place."""
    metadata = _argument_kernel(_SCALAR, _FIELD_INC).metadata
    message = f"cannot assign to field '{attribute}'"
    with pytest.raises(FrozenInstanceError, match=message):
        setattr(metadata.meta_args[index], attribute, value)


def test_invalid_iteration_space():
    """Reject an unsupported operates_on value during metadata parsing."""
    message = (
        f"Invalid kernel metadata in 'testkern_arg_type': Expected "
        f"operates_on to be one of {LFRicConstants().VALID_ITERATION_SPACES} "
        f"but found 'colours'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_FIELD_INC, operates_on="colours")


@pytest.mark.parametrize("entries", [
    (_SCALAR, "arg_type(gh_scalar, gh_integer, gh_read)"),
    (_SCALAR,),
])
def test_scalar_only_kernel(entries):
    """Identify scalar-only arguments in a cell-column kernel."""
    message = (
        f"In 'testkern_arg_type': A kernel operating on 'cell_column' must "
        f"contain at least one field or operator argument. Found "
        f"{list(entries)}.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(*entries)


@pytest.mark.parametrize("entries", [
    (_FIELD_READ,), (_SCALAR, _FIELD_READ, _LMA_READ)])
def test_read_only_kernel(entries):
    """Report the full argument list when no argument is updated."""
    message = (
        f"In 'testkern_arg_type': Kernel 'testkern_arg_type' must update at "
        f"least one argument but all arguments are read-only. "
        f"Found {list(entries)}.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(*entries)


def test_multiple_updated_field_and_operator():
    """Parse a kernel that updates both a field and an LMA operator."""
    operator = (
        "arg_type(gh_operator, gh_real, gh_write, any_space_1, any_space_1)")
    metadata = _argument_kernel(_FIELD_INC, operator, _FIELD_READ).metadata
    assert [(arg.label, arg.access) for arg in metadata.meta_args
            if arg.access != "gh_read"] == [
                ("gh_field", "gh_inc"), ("gh_operator", "gh_write")]


@pytest.mark.parametrize("entry, descriptor, position, valid, value", [
    (_CMA_WRITE.replace("gh_real", "gh_unreal"),
     "operator datatype descriptor", 2, "VALID_OPERATOR_DATA_TYPES",
     "gh_unreal"),
    ("arg_type(gh_operator, gh_clear, gh_read, w2, w2)",
     "operator datatype descriptor", 2, "VALID_OPERATOR_DATA_TYPES",
     "gh_clear"),
    ("arg_type(gh_operator, gh_real, gh_inc, w2, w2)",
     "operator access descriptor", 3, "VALID_OPERATOR_ACCESS_TYPES", "gh_inc"),
    ("arg_type(gh_operator, gh_real, gh_reduction, w2, w2)",
     "operator access descriptor", 3, "VALID_OPERATOR_ACCESS_TYPES",
     "gh_reduction"),
    ("arg_type(gh_operator, gh_real, gh_read, wbroke, w2)",
     "function_space_to", 4, "VALID_FUNCTION_SPACE_NAMES", "wbroke"),
    ("arg_type(gh_operator, gh_real, gh_read, w2, wbroke)",
     "function_space_from", 5, "VALID_FUNCTION_SPACE_NAMES", "wbroke"),
])
def test_operator_errors(entry, descriptor, position, valid, value):
    """Identify the rejected operator value and its position and choices."""
    message = (
        f"Invalid kernel metadata in 'testkern_arg_type': Invalid operator "
        f"metadata in '{entry}'. Expected {descriptor} (argument {position} "
        f"of arg_type) to be one of {getattr(LFRicConstants(), valid)} "
        f"but found '{value}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


def test_lma_descriptor():
    """Preserve the operator's datatype, access and function spaces."""
    entry = "arg_type(gh_operator, gh_real, gh_read, w2, w2)"
    metadata = _argument_kernel(_FIELD_INC, entry).metadata
    operator = metadata.meta_args[1]
    assert operator == OperatorArgMetadata("gh_real", "gh_read", "w2", "w2")
    assert operator.label == "gh_operator"
    assert operator.fortran_string() == entry


def test_lma_integer_field():
    """Identify the integer field used alongside an LMA operator."""
    field = "arg_type(gh_field, gh_integer, gh_read, w3)"
    message = (
        f"In 'testkern_arg_type': A kernel with an operator argument must "
        f"only contain real-valued field arguments. Found: '{field}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_FIELD_INC, _LMA_READ, field)


_COARSE = ("arg_type(gh_field, gh_real, gh_inc, any_space_1, "
           "mesh_arg=gh_coarse)")
_FINE = "arg_type(gh_field, gh_real, gh_read, any_space_2, mesh_arg=gh_fine)"


@pytest.mark.parametrize("coarse_size, fine_size", [(2, 2), (3, None)])
def test_intergrid_field_vectors(coarse_size, fine_size):
    """Preserve vector lengths and mesh identifiers in inter-grid kernels."""
    coarse = _COARSE.replace("gh_field", f"gh_field*{coarse_size}")
    fine = _FINE
    if fine_size:
        fine = fine.replace("gh_field", f"gh_field*{fine_size}")
    metadata = _argument_kernel(coarse, fine).metadata
    assert metadata.is_intergrid
    assert metadata.meta_args[0].vector_length == str(coarse_size)
    if fine_size:
        assert metadata.meta_args[1].vector_length == str(fine_size)
    else:
        assert isinstance(metadata.meta_args[1], InterGridArgMetadata)
    assert tuple(arg.fortran_string() for arg in metadata.meta_args) == (
        coarse, fine)


@pytest.mark.parametrize("mesh", ["gh_fine", "gh_coarse"])
def test_intergrid_single_mesh(mesh):
    """Name the required meshes and the one actually supplied."""
    message = (
        f"In 'testkern_arg_type': Inter-grid kernels require fields on both "
        f"meshes ['gh_coarse', 'gh_fine'] but found fields only on "
        f"['{mesh}'].")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_COARSE.replace("gh_coarse", mesh),
                         _FINE.replace("gh_fine", mesh))


@pytest.mark.parametrize("entry, reason", [
    (_COARSE.replace("mesh_arg", "mesh_ar"),
     "Unexpected named arg_type metadata argument(s): ['mesh_ar']. "
     "Found: '{entry}'."),
    (_FIELD_READ, "Every field argument of an inter-grid kernel must "
     "specify mesh_arg but it is missing from '{entry}'."),
    (_SCALAR, "Every argument of an inter-grid kernel must be a "
     "field or field vector ('gh_field'), but found "
     "'gh_scalar' in '{entry}'."),
])
def test_intergrid_invalid_entry(entry, reason):
    """Distinguish misspelt mesh keywords, missing meshes and non-fields."""
    message = f"In 'testkern_arg_type': {reason.format(entry=entry)}"
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_COARSE, _FINE, entry)


def test_intergrid_invalid_mesh():
    """Show the invalid mesh value and both supported alternatives."""
    entry = _COARSE.replace("gh_coarse", "gh_rubbish")
    message = (
        f"Invalid kernel metadata in 'testkern_arg_type': Invalid field "
        f"metadata in '{entry}'. Expected mesh_arg to be one of "
        f"['gh_coarse', 'gh_fine'] but found 'gh_rubbish'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry, _FINE)


def test_intergrid_shared_space():
    """Identify function spaces used on both meshes."""
    space = "any_discontinuous_space_1"
    coarse = _COARSE.replace("any_space_1", space).replace(
        "gh_inc", "gh_readwrite")
    message = (
        f"In 'testkern_arg_type': Fields on different meshes of an "
        f"inter-grid kernel must use different function spaces. Found "
        f"['{space}'] on both 'gh_coarse' and 'gh_fine'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(coarse, _FINE.replace("any_space_2", space))


def test_cma_iteration_space():
    """CMA operations must iterate over cell columns."""
    with pytest.raises(ParseError, match=(
        r"CMA kernels must operate on cell_column but found 'domain'\."
    )):
        _argument_kernel(_CMA_WRITE, operates_on="domain")


@pytest.mark.parametrize("operation, entries", [
    ("assembly", (_LMA_READ, _CMA_WRITE, _FIELD_READ, _SCALAR)),
    ("assembly", (_LMA_READ.replace("any_space_1", "any_space_3"),
                  _CMA_WRITE, _FIELD_READ, _SCALAR)),
    ("apply", (_FIELD_INC, _FIELD_READ, _CMA_READ)),
    ("matrix-matrix", (_CMA_READ, _CMA_READ, _CMA_READ, _CMA_WRITE)),
    ("matrix-matrix", (_CMA_READ, _SCALAR, _CMA_READ, _CMA_WRITE)),
    ("matrix-matrix", (_SCALAR, _SCALAR, _CMA_READ, _CMA_WRITE)),
])
def test_cma_operations(operation, entries):
    """Parse CMA kernels and preserve each argument and its space order."""
    metadata = _argument_kernel(*entries).metadata
    assert metadata.kernel_type == f"cma-{operation}"
    assert metadata.cma_operation == operation
    assert tuple(arg.fortran_string() for arg in metadata.meta_args) == entries
    for arg in metadata.meta_args:
        if arg.label == "gh_columnwise_operator":
            assert isinstance(arg, ColumnwiseOperatorArgMetadata)
            assert arg.function_space_to == "any_space_1"
            assert arg.function_space_from == "any_space_2"


@pytest.mark.parametrize("access", ["gh_write", "gh_readwrite"])
@pytest.mark.parametrize("count", [2, 3])
def test_cma_assembly_multiple_writes(access, count):
    """Report every updated CMA operator in an invalid assembly kernel."""
    extra = _CMA_WRITE.replace("gh_write", access)
    message = (
        f"In 'testkern_arg_type': A CMA assembly kernel must have exactly "
        f"one CMA operator and write to it. The kernel declares {count} "
        f"and writes to {count}.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_LMA_READ, _CMA_WRITE, *([extra] * (count - 1)),
                         _SCALAR)


@pytest.mark.parametrize("access", ["gh_write", "gh_readwrite"])
@pytest.mark.parametrize("other_lma", [(), (_LMA_READ,)])
def test_cma_assembly_lma_access(access, other_lma):
    """Reject a written LMA even when a read-only LMA is also present."""
    entry = _LMA_READ.replace("gh_read", access)
    message = (
        f"In 'testkern_arg_type': A CMA assembly kernel may only read LMA "
        f"operators but found '{access}' in '{entry}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(*other_lma, entry, _CMA_WRITE, _FIELD_READ, _SCALAR)


@pytest.mark.parametrize("entries, operators, fields, written", [
    ((_CMA_WRITE, _FIELD_READ, _SCALAR), 1, 1, True),
    ((_FIELD_READ, _SCALAR, _CMA_READ, _CMA_WRITE), 2, 1, True),
    ((_FIELD_INC, _FIELD_READ, _CMA_READ, _CMA_READ), 2, 2, False),
    ((_FIELD_INC, _FIELD_READ, _FIELD_READ, _CMA_READ), 1, 3, False),
    ((_FIELD_READ, _CMA_READ), 1, 1, False),
])
def test_cma_apply_argument_counts(entries, operators, fields, written):
    """Report invalid counts and flag a missing LMA for assembly."""
    message = (
        f"In 'testkern_arg_type': A CMA apply kernel requires one read-only "
        f"CMA operator and two fields. The CMA operator count is {operators} "
        f"and the field count is {fields}.")
    if written:
        message += (
            f" Writing to '{_CMA_WRITE}' requires a read-only LMA operator "
            f"for assembly.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(*entries)


@pytest.mark.parametrize("entries, reason", [
    ((_CMA_READ, _LMA_READ),
     "A CMA assembly kernel must have exactly one CMA operator and write "
     "to it. The kernel declares 1 and writes to 0."),
    ((_LMA_READ.replace("gh_read", "gh_write"), _FIELD_READ, _CMA_READ),
     "A CMA assembly kernel must have exactly one CMA operator and write "
     "to it. The kernel declares 1 and writes to 0."),
    ((_FIELD_INC, _FIELD_READ.replace("gh_read", "gh_inc"), _CMA_READ),
     "A CMA apply kernel requires one read and one written field. "
     "Found 0 read-only fields and 2 written fields."),
    ((_FIELD_INC.replace("gh_inc", "gh_read"), _FIELD_READ, _CMA_READ),
     "A CMA apply kernel requires one read and one written field. "
     "Found 2 read-only fields and 0 written fields."),
    ((_SCALAR, _CMA_WRITE),
     "A CMA matrix-matrix kernel must write exactly one CMA operator and "
     "read at least one other. The kernel writes to 1 and reads from 0."),
    ((_CMA_READ, _SCALAR),
     "A CMA matrix-matrix kernel must write exactly one CMA operator and "
     "read at least one other. The kernel writes to 0 and reads from 1."),
    ((_CMA_WRITE, "arg_type(gh_scalar_array, gh_real, gh_read, 1)"),
     "A CMA matrix-matrix kernel may only contain CMA operators and scalars "
     "but found 'arg_type(gh_scalar_array, gh_real, gh_read, 1)'."),
])
def test_cma_argument_errors(entries, reason):
    """Explain the invalid combination of arguments for each CMA operation."""
    with pytest.raises(ParseError, match=re.escape(
            f"In 'testkern_arg_type': {reason}")):
        _argument_kernel(*entries)


@pytest.mark.parametrize("access", ["gh_write", "gh_readwrite"])
def test_cma_matrix_multiple_writes(access):
    """Count read-write operators as writes in a matrix product."""
    message = (
        "In 'testkern_arg_type': A CMA matrix-matrix kernel must write "
        "exactly one CMA operator and read at least one other. "
        "The kernel writes to 2 and reads from 1.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_CMA_WRITE.replace("gh_write", access), _SCALAR,
                         _CMA_READ, _CMA_WRITE)


@pytest.mark.parametrize("direction, expected", [
    ("to", "any_space_1"), ("from", "any_space_2")])
def test_cma_apply_spaces(direction, expected):
    """Identify which field fails to match the CMA operator's spaces."""
    fields = [entry.replace(expected, "any_space_3")
              for entry in (_FIELD_INC, _FIELD_READ)]
    field = fields[0 if direction == "to" else 1]
    message = (
        f"In 'testkern_arg_type': The field '{field}' must match the CMA "
        f"operator's '{direction}' space '{expected}' but is on "
        f"'any_space_3'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(*fields, _CMA_READ)


@pytest.mark.parametrize("operators, field", [
    ((_LMA_READ, _CMA_WRITE), _FIELD_READ.replace("gh_field", "gh_field*3")),
    ((_CMA_READ, _FIELD_READ), _FIELD_INC.replace("gh_field", "gh_field*3")),
    ((_LMA_READ, _CMA_WRITE), "arg_type(gh_field, gh_real, gh_read, "
                              "any_space_1, stencil(x1d))"),
    ((_CMA_READ, _FIELD_INC), "arg_type(gh_field, gh_real, gh_read, "
                              "any_space_2, stencil(x1d))"),
])
def test_cma_vector_and_stencil_fields(operators, field):
    """Reject vector and stencil fields in assembly and apply kernels."""
    message = (
        f"In 'testkern_arg_type': CMA kernels may not use vector or stencil "
        f"arguments. Found: '{field}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(*operators, field)


@pytest.mark.parametrize("option", ["nlayers", "ndata"])
def test_cma_field_counts(option):
    """Identify the non-default field count in a CMA assembly kernel."""
    field = (f"arg_type(gh_field, gh_real, gh_read, any_space_1, "
             f"{option}='bad')")
    message = (
        f"In 'testkern_arg_type': CMA kernels require arguments with "
        f"default NDATA and NLAYERS. Found: '{field}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_LMA_READ, _CMA_WRITE, field, _SCALAR)


def test_cma_integer_field():
    """Identify the integer field in an invalid CMA apply kernel."""
    field = _FIELD_READ.replace("gh_real", "gh_integer")
    message = (
        f"In 'testkern_arg_type': CMA kernels may only contain real-valued "
        f"fields but found 'gh_integer' in '{field}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_FIELD_INC, field, _CMA_READ)


@pytest.mark.parametrize("length, access", [(2, "gh_write"), (3, "gh_write"),
                                            (4, "gh_read")])
def test_cma_vector_operator(length, access):
    """Reject vector notation on read and written columnwise operators."""
    entry = (f"arg_type(gh_columnwise_operator * {length}, gh_real, "
             f"{access}, any_space_1, any_space_2)")
    message = (
        f"In 'testkern_arg_type': Vector notation is only supported for "
        f"'gh_field' metadata but found 'gh_columnwise_operator' in "
        f"'{entry}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("entry, reason", [
    ("arg_typ(gh_field, gh_real, gh_read, w2)",
     "Each meta_args entry must use the arg_type constructor, "
     "but found: '{entry}'."),
    ("arg_type(gh_operato, gh_real, gh_read, w2, w2)",
     "The first argument of arg_type must be one of {types}, "
     "but found 'gh_operato' in '{entry}'."),
    ("arg_type(gh_field, gh_real, gh_write, wchi)",
     "{entry} specifies writing to the read-only function space 'wchi'."),
    ("arg_type(gh_operator, gh_real, gh_read, w2, w2, w2)",
     "Operator metadata must have five arguments but found 6 in '{entry}'."),
    ("arg_type(gh_operator * 3, gh_real, gh_read, w2, w2)",
     "Vector notation is only supported for 'gh_field' metadata but found "
     "'gh_operator' in '{entry}'."),
    ("arg_type(gh_operator, gh_real, gh_read, w0)",
     "Operator metadata must have five arguments but found 4 in '{entry}'."),
    ("arg_type(gh_columnwise_operator, gh_real, gh_read, any_space_1, "
     "stencil(cross))",
     "Invalid operator metadata in '{entry}'. Expected a Metadata Name "
     "or Literal but found 'stencil(cross)'."),
    ("arg_type(gh_columnwise_operator, gh_real, gh_write, any_space_1, "
     "any_space_2, stencil(cross))",
     "Operator metadata must have five arguments but found 6 in '{entry}'."),
    ("arg_type(gh_scalar, gh_real)",
     "Each arg_type constructor must have at least three arguments, "
     "but found 2 in '{entry}'."),
    ("arg_type(gh_scalar, gh_integer, gh_read, w1)",
     "Scalar metadata must have three arguments but found 4 in '{entry}'."),
    ("arg_type(gh_scalar * 3, gh_real, gh_read)",
     "Vector notation is only supported for 'gh_field' metadata but found "
     "'gh_scalar' in '{entry}'."),
    ("arg_type(gh_hedge, gh_real, gh_inc, w1)",
     "The first argument of arg_type must be one of {types}, "
     "but found 'gh_hedge' in '{entry}'."),
    ("arg_type(gh_field, gh_real, gh_inc)",
     "Field metadata requires at least 4 positional arguments. Expected a "
     "function space as argument 4 but found only 3 positional arguments "
     "in '{entry}'."),
    ("arg_type(gh_field, gh_real, gh_inc, w1, w1, w2, w3, w3)",
     "each 'arg_type' entry must have at most 7 arguments. Found: '{entry}'."),
    ("arg_type(gh_field, gh_real, gh_read, w2, stencil(cross), w1, w1, w2)",
     "each 'arg_type' entry must have at most 7 arguments. Found: '{entry}'."),
    ("arg_type(gh_field + 3, gh_real, gh_inc, w1)",
     "Field vectors must use multiplication syntax 'gh_field*n', "
     "but found: '{entry}'."),
])
def test_argument_constructor_errors(entry, reason):
    """Identify the kernel and malformed constructor in structural errors."""
    message = "In 'testkern_arg_type': " + reason.format(
        entry=entry, types=LFRicConstants().VALID_ARG_TYPE_NAMES)
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("entry, reason", [
    ("arg_type(gh_field, gh_unreal, gh_inc, w1)",
     "Expected field datatype descriptor (argument 2 of arg_type) "
     "to be one of {const.VALID_FIELD_DATA_TYPES} but found 'gh_unreal'."),
    ("arg_type(gh_field, gh_double, gh_read, w3)",
     "Expected field datatype descriptor (argument 2 of arg_type) "
     "to be one of {const.VALID_FIELD_DATA_TYPES} but found 'gh_double'."),
    ("arg_type(gh_field, gh_real, gh_reduction, w2)",
     "Expected field access descriptor (argument 3 of arg_type) "
     "to be one of {const.VALID_FIELD_ACCESS_TYPES} but found "
     "'gh_reduction'."),
    ("arg_type(gh_field, gh_real, gh_inc, w4)",
     "Expected field function space (argument 4 of arg_type) "
     "to be one of {const.VALID_FUNCTION_SPACE_NAMES} but found 'w4'."),
    ("arg_type(gh_field, gh_integer, gh_read, w10)",
     "Expected field function space (argument 4 of arg_type) "
     "to be one of {const.VALID_FUNCTION_SPACE_NAMES} but found 'w10'."),
    ("arg_type(gh_field * n, gh_real, gh_inc, w1)",
     "Vector length must be an integer string but found 'n'."),
    ("arg_type(gh_field * 1, gh_real, gh_inc, w1)",
     "Vector length must be greater than one but found '1'."),
])
def test_invalid_field_descriptor(entry, reason):
    """Report the field entry, invalid value and permitted choices."""
    message = (
        f"Invalid kernel metadata in 'testkern_arg_type': "
        f"Invalid field metadata in '{entry}'. "
        f"{reason.format(const=LFRicConstants())}")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("spaces, continuity, operates_on, access", [
    ("VALID_DISCONTINUOUS_NAMES", "discontinuous", "cell_column", "gh_inc"),
    ("CONTINUOUS_FUNCTION_SPACES", "continuous", "cell_column",
     "gh_readwrite"),
    ("VALID_ANY_SPACE_NAMES", "continuous", "cell_column", "gh_readwrite"),
    ("VALID_ANY_SPACE_NAMES", "continuous", "dof", "gh_inc"),
    ("VALID_ANY_SPACE_NAMES", "continuous", "dof", "gh_readinc"),
])
def test_field_kernel_access_errors(spaces, continuity, operates_on, access):
    """Check access diagnostics for every space in each category."""
    if continuity == "discontinuous":
        datatype = "gh_integer"
    else:
        datatype = "gh_real"
    if access == "gh_readwrite":
        allowed = ["gh_read", "gh_write", "gh_inc", "gh_readinc"]
    else:
        allowed = ["gh_read", "gh_write", "gh_readwrite"]
    for space in getattr(LFRicConstants(), spaces):
        entry = f"arg_type(gh_field, {datatype}, {access}, {space})"
        message = (
            f"For a kernel operating on '{operates_on}', fields on function "
            f"space '{space}' (treated as {continuity}) must have one of "
            f"the following accesses {allowed} but found '{access}' in "
            f"'{entry}'.")
        with pytest.raises(ParseError, match=re.escape(message)):
            _argument_kernel(entry, operates_on=operates_on)


def test_stencil_metadata():
    """Parse each supported stencil alongside a field without a stencil."""
    for stencil in LFRicConstants().VALID_STENCIL_TYPES:
        entry = f"arg_type(gh_field, gh_real, gh_read, w2, stencil({stencil}))"
        kernel = _argument_kernel("arg_type(gh_field, gh_real, gh_inc, w1)",
                                  entry)
        plain, field = kernel.metadata.meta_args
        assert plain.stencil is None
        assert field == FieldArgMetadata("gh_real", "gh_read", "w2",
                                         stencil=stencil)
        assert field.label == "gh_field"
        assert str(field.access_type) == "READ"
        assert field.fortran_string() == entry


@pytest.mark.parametrize("specification, reason", [
    *[(value, "Expected stencil(type[, extent]) as argument 5 of arg_type "
       "but found '{value}'")
      for value in ("1", "stencil", "stenci(cross)")],
    ("stencil()", "Expected stencil(type[, extent]) with 1 or 2 arguments "
     "but found 0"),
    ("stencil(cross, 1, 1)", "Expected stencil(type[, extent]) with 1 or 2 "
     "arguments but found 3"),
    ("stencil(cross), extra", "Field metadata accepts at most 5 positional "
     "arguments but found 6"),
])
def test_invalid_stencil_form(specification, reason):
    """Identify a malformed stencil specification in the field entry."""
    entry = f"arg_type(gh_field, gh_real, gh_read, w2, {specification})"
    message = (
        f"In 'testkern_arg_type': {reason.format(value=specification)} "
        f"in '{entry}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("value", ["1", "cros", "x1d(xx)"])
def test_invalid_stencil_type(value):
    """Report the rejected stencil type and all permitted names."""
    entry = f"arg_type(gh_field, gh_real, gh_read, w2, stencil({value}))"
    message = (
        f"In 'testkern_arg_type': Expected a stencil type name from "
        f"{LFRicConstants().VALID_STENCIL_TYPES} but found '{value}' in "
        f"'{entry}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("extent", ["x1d", "0", "-1", "1.0", "'2'"])
def test_invalid_stencil_extent(extent):
    """Reject extents that are not positive integer literals."""
    entry = f"arg_type(gh_field, gh_real, gh_read, w2, stencil(x1d, {extent}))"
    message = (
        f"In 'testkern_arg_type': Stencil extent must be a positive integer "
        f"literal but found '{extent}' in '{entry}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("stencil, extent", [("x1d", 1), ("cross", 2)])
def test_fixed_stencil_extent(stencil, extent):
    """Distinguish valid but unsupported fixed extents from invalid ones."""
    entry = (
        f"arg_type(gh_field, gh_real, gh_read, w2, stencil({stencil}, "
        f"{extent}))")
    message = (
        f"Kernels with fixed stencil extents are not currently supported. "
        f"Found extent {extent} in '{entry}'.")
    with pytest.raises(NotImplementedError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("access", ["gh_inc", "gh_write"])
def test_stencil_read_only(access):
    """Identify a stencilled field with a non-read access in the kernel."""
    entry = f"arg_type(gh_field, gh_real, {access}, w2, stencil(cross))"
    message = (
        f"In 'testkern_arg_type': In the LFRic API a field with a stencil "
        f"access must be read-only ('gh_read'), but found '{access}' "
        f"in '{entry}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


@pytest.mark.parametrize("datatype, access, reason", [
    ("gh_unreal", "gh_read",
     "Expected scalar datatype descriptor (argument 2 of arg_type) "
     "to be one of {const.VALID_SCALAR_DATA_TYPES} but found 'gh_unreal'."),
    *[(datatype, access,
       "Expected scalar access descriptor (argument 3 of arg_type) "
       "to be one of {const.VALID_SCALAR_ACCESS_TYPES} but found '{access}'.")
      for datatype, access in [("gh_integer", "gh_ead"),
                               ("gh_integer", "gh_write"),
                               ("gh_real", "gh_inc"),
                               ("gh_logical", "gh_readwrite")]],
    *[(datatype, "gh_reduction",
       "Reduction access 'gh_reduction' requires a real scalar "
       "('gh_real') but found '{datatype}'.")
      for datatype in ("gh_integer", "gh_logical")],
])
def test_invalid_scalar_descriptor(datatype, access, reason):
    """Identify the scalar entry, rejected value and applicable rule."""
    entry = f"arg_type(gh_scalar, {datatype}, {access})"
    detail = reason.format(const=LFRicConstants(), datatype=datatype,
                           access=access)
    message = (
        f"Invalid kernel metadata in 'testkern_arg_type': "
        f"Invalid scalar metadata in '{entry}'. {detail}")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(entry)


def test_scalar_reduction_with_updated_field():
    """Reject a scalar reduction even when a field is also updated."""
    message = (
        "In 'testkern_arg_type': A user-supplied LFRic kernel must not "
        "write/update a scalar argument but kernel 'testkern_arg_type' does. "
        "Found: 'arg_type(gh_scalar, gh_real, gh_reduction)'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel("arg_type(gh_scalar, gh_real, gh_reduction)",
                         "arg_type(gh_field, gh_real, gh_inc, w1)")


@pytest.mark.parametrize("datatype, ndims", [
    ("gh_real", 1), ("gh_integer", 2), ("gh_logical", 4)])
def test_scalar_array_from_psyir(datatype, ndims):
    """Parse and reproduce each supported scalar-array datatype."""
    source = f"arg_type(gh_scalar_array, {datatype}, gh_read, {ndims})"
    array = LFRicArgumentMetadata.create_from_psyir(_expression(source))
    assert array == ScalarArrayArgMetadata(datatype, "gh_read", ndims)
    assert array.label == "gh_scalar_array"
    assert array.fortran_string() == source


@pytest.mark.parametrize("arguments, message", [
    ("gh_scalar_array, gh_real, gh_read, 0.5",
     r"invalid literal for int\(\).*'0\.5'"),
    ("gh_scalar_array, gh_real, gh_read, 0",
     r"dimensions must be an integer greater than or equal to one"),
    *[(f"gh_scalar_array, {datatype}, gh_read, 1",
       f"scalar-array datatype descriptor.*'{datatype}'")
      for datatype in ("gh_unreal", "gh_frac", "gh_illogical")],
    *[(f"gh_scalar_array, gh_real, {access}, 1",
       f"scalar-array access descriptor.*'{access}'")
      for access in ("gh_write", "gh_inc", "gh_readwrite", "gh_reduction")],
])
def test_scalar_array_parse_errors(arguments, message):
    """Reject invalid scalar-array dimensions, datatypes and access modes."""
    node = _expression(f"arg_type({arguments})")
    with pytest.raises(ValueError, match=message):
        LFRicArgumentMetadata.create_from_psyir(node)


@pytest.mark.parametrize("option, nlayers, ndata", [
    ("nlayers='double'", "double", "1"),
    ("ndata='2'", "", "2"),
])
def test_field_count_options(option, nlayers, ndata):
    """Parsing one field count option preserves the default for the other."""
    node = _expression(f"arg_type(gh_field, gh_real, gh_read, w3, {option})")
    field = LFRicArgumentMetadata.create_from_psyir(node)
    assert field.nlayers == nlayers
    assert field.ndata == ndata


def test_argument_metadata_abstract():
    """The common interface cannot be instantiated directly."""
    with pytest.raises(TypeError, match="abstract"):
        # pylint: disable=abstract-class-instantiated
        LFRicArgumentMetadata()


def test_argument_create_from_psyir_variants():
    """Test parsing every supported arg_type constructor variant."""
    cases = [
        ("arg_type(gh_scalar, gh_real, gh_read)", ScalarArgMetadata),
        ("arg_type(gh_scalar_array, gh_real, gh_read, 2)",
         ScalarArrayArgMetadata),
        ("arg_type(gh_operator, gh_real, gh_read, w0, w1)",
         OperatorArgMetadata),
        ("arg_type(gh_columnwise_operator, gh_real, gh_read, w0, w1)",
         ColumnwiseOperatorArgMetadata),
        ("arg_type(gh_field, gh_real, gh_read, w0)", FieldArgMetadata),
        ("arg_type(gh_field*2, gh_real, gh_read, w0)",
         FieldVectorArgMetadata),
        ("arg_type(gh_field, gh_real, gh_read, w0, mesh_arg=gh_coarse)",
         InterGridArgMetadata),
        ("arg_type(gh_field*2, gh_real, gh_read, w0, "
         "mesh_arg=gh_fine)", InterGridVectorArgMetadata),
        ("arg_type(gh_field, gh_real, gh_read, w0, stencil(x1d), "
         "nlayers='nl', ndata='2')", FieldArgMetadata),
    ]
    for expression, expected_type in cases:
        argument = LFRicArgumentMetadata.create_from_psyir(
            _expression(expression))
        assert isinstance(argument, expected_type)
        assert isinstance(argument, LFRicArgumentMetadata)
        assert str(argument.access_type) == "READ"
        reparsed = LFRicArgumentMetadata.create_from_psyir(
            _expression(argument.fortran_string()))
        assert reparsed == argument


@pytest.mark.parametrize("expression, message", [
    ("1", (
        r"Expected a metadata constructor to be a PSyIR Call but found "
        r"'Literal' in '1'\."
    )),
    ("func_type(w0, gh_basis + gh_diff_basis)",
     (
         r"Expected a metadata name or literal but found "
         r"'BinaryOperation' in '"
     )),
])
def test_meta_funcs_create_from_psyir_errors(expression, message):
    """Test invalid func_type constructor forms."""
    with pytest.raises(ParseError, match=message):
        MetaFuncsArgMetadata.create_from_psyir(_expression(expression))


@pytest.mark.parametrize("entry, reason", [
    ("funced_up_type(w2, gh_diff_basis)",
     "Each meta_funcs entry must use the 'func_type' constructor. "
     "Found: '{entry}'."),
    ("func_type(w1)",
     "A 'func_type' constructor requires a function space and one or two "
     "operators. The argument count is 1 in '{entry}'."),
    ("func_type(w1, gh_basis, gh_diff_basis, gh_basis)",
     "A 'func_type' constructor requires a function space and one or two "
     "operators. The argument count is 4 in '{entry}'."),
    ("func_type(w4, gh_basis, gh_diff_basis)",
     "Invalid meta_funcs entry '{entry}'. Expected meta_funcs function space "
     "(argument 1 of func_type) to be one of "
     "{const.VALID_FUNCTION_SPACE_NAMES} but found 'w4'."),
    ("func_type(w2, gh_dif_basis)",
     "Expected meta_funcs operators from {const.VALID_METAFUNC_NAMES} "
     "but found ['gh_dif_basis'] in '{entry}'."),
    ("func_type(w2, 1)",
     "Expected meta_funcs operators from {const.VALID_METAFUNC_NAMES} "
     "but found ['1'] in '{entry}'."),
    ("func_type(w3, gh_basis, gh_basis)",
     "Basis-function operator 'gh_basis' is repeated in '{entry}'."),
    ("func_type(w1, gh_basis, gh_diff_basis)",
     "Function space 'w1' is repeated in meta_funcs. Found: '{entry}'."),
    ("func_type(w0, gh_basis, gh_diff_basis)",
     "Function space 'w0' in meta_funcs does not exist in meta_args. "
     "Available spaces are ['w1', 'w2', 'w3']. Found: '{entry}'."),
])
def test_meta_funcs_entry_errors(entry, reason):
    """Check the invalid meta_funcs entry in its kernel context."""
    components = f"""
    type(func_type), dimension(2) :: meta_funcs = (/ &
      func_type(w1, gh_basis), {entry} /)
    integer :: gh_shape = gh_quadrature_xyoz
"""
    message = "In 'testkern_arg_type': " + reason.format(
        entry=entry, const=LFRicConstants())
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel("arg_type(gh_field, gh_real, gh_inc, w1)",
                         "arg_type(gh_operator, gh_real, gh_read, w2, w2)",
                         "arg_type(gh_field, gh_real, gh_read, w3)",
                         components=components)


_REF_ELEMENT = """type(reference_element_data_type), dimension(3) :: &
      meta_reference_element = (/ &
        reference_element_data_type(outward_normals_to_faces), &
        reference_element_data_type(normals_to_horizontal_faces), &
        reference_element_data_type(normals_to_vertical_faces) /)"""


def test_reference_element_properties():
    """Preserve the requested reference-element properties and their order."""
    metadata = _argument_kernel(_FIELD_INC, components=_REF_ELEMENT).metadata
    assert [item.reference_element for item in metadata.meta_ref_element] == [
        "outward_normals_to_faces", "normals_to_horizontal_faces",
        "normals_to_vertical_faces"]


@pytest.mark.parametrize("old, new, reason", [
    ("normals_to_vertical_faces", "not_a_property",
     "Invalid meta_reference_element entry "
     "'reference_element_data_type(not_a_property)'. Expected "
     "reference-element property to be one of {const.VALID_REF_ELEMENT_NAMES} "
     "but found 'not_a_property'."),
    ("dimension(3)", "dimension(4)",
     "Metadata component 'meta_reference_element' has extent 4 but its "
     "constructor contains 3 values."),
    ("meta_reference_element", "meta_ref_elem",
     "Unexpected LFRic metadata component(s): ['meta_ref_elem']."),
    ("reference_element_data_type(outward_normals_to_faces)",
     "ref_element_data_type(outward_normals_to_faces)",
     "meta_reference_element entries must use the reference_element_data_type "
     "constructor but found "
     "'ref_element_data_type(outward_normals_to_faces)'."),
    ("normals_to_horizontal_faces", "normals_to_vertical_faces",
     "Duplicate reference-element property 'normals_to_vertical_faces' in "
     "meta_reference_element."),
    ("normals_to_vertical_faces", "",
     "Expected one reference-element property but found 0 in "
     "'reference_element_data_type()'."),
    ("normals_to_vertical_faces",
     "normals_to_vertical_faces, normals_to_faces",
     "Expected one reference-element property but found 2 in "
     "'reference_element_data_type(normals_to_vertical_faces, "
     "normals_to_faces)'."),
], ids=["property", "extent", "component", "constructor", "duplicate",
        "empty", "multiple"])
def test_reference_element_errors(old, new, reason):
    """Identify invalid reference-element declarations and properties."""
    message = "In 'testkern_arg_type': " + reason.format(
        const=LFRicConstants())
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(_FIELD_INC, components=_REF_ELEMENT.replace(old, new))


def test_create_language_metadata_from_psyir_errors():
    """Test type checking when creating language metadata from a symbol."""
    for invalid in ("not a symbol", Container("node")):
        with pytest.raises(TypeError, match=(
            r"Expected a DataTypeSymbol but found '.*'\."
        )):
            LFRicKernelMetadata.create_from_psyir(invalid)
    symbol = DataTypeSymbol("bad_type", ScalarType.real_type())
    with pytest.raises(TypeError, match=(
        r"Expected kernel metadata to use 'StructureType' but found "
        r"'ScalarType'\."
    )):
        LFRicKernelMetadata.create_from_psyir(symbol)


@pytest.mark.parametrize("component, constructor, expected", [
    ("meta_reference_element", "reference_element_data_type",
     "Expected a metadata derived type constructor to be a PSyIR Call"),
    ("meta_mesh", "mesh_data_type",
     "Expected a metadata constructor to be a PSyIR Call"),
])
def test_optional_metadata_requires_constructor(
        component, constructor, expected, fortran_reader):
    """Optional metadata arrays must contain structure constructors."""
    metadata = _kernel_metadata([
        FieldArgMetadata("gh_real", "gh_write", "w0")])
    source = metadata.fortran_string().replace(
        "  CONTAINS", f"  type({constructor}) :: {component}(1) = (/1/)\n"
        "  CONTAINS")
    with pytest.raises(ParseError, match=(
        rf"In 'test_type': {expected} +but found 'Literal'\."
    )):
        Kernel.create_from_psyir(
            LFRicKernelMetadata, fortran_reader.psyir_from_source(
                f"module test_mod\n{source}\ncontains\n"
                "subroutine test_code()\nend subroutine\nend module"))


@pytest.mark.parametrize("component, message", [
    ("integer :: unexpected = 1",
     (
         r"Unexpected LFRic metadata component\(s\): \[.*\]\."
     )),
    ("type(mesh_data_type), dimension(1) :: meta_mesh = (/ &\n"
     "reference_element_data_type(normals_to_horizontal_faces) /)",
     (
         r"meta_mesh entries must use the mesh_data_type "
         r"constructor\."
     )),
    ("type(mesh_data_type), dimension(2) :: meta_mesh = (/ &\n"
     "mesh_data_type(adjacent_face), mesh_data_type(adjacent_face) /)",
     (
         r"meta_mesh must not contain duplicates\."
     )),
])
def test_declaration_component_errors(component, message):
    """Test invalid optional components in language-level metadata."""
    source = f"""
module bad_mod
  type, extends(kernel_type) :: bad_type
    type(arg_type), dimension(1) :: meta_args = (/ &
      arg_type(gh_field, gh_real, gh_write, w0) /)
    {component}
    integer :: operates_on = cell_column
  end type bad_type
end module bad_mod
"""
    root = FortranReader().psyir_from_source(source)
    symbol = root.walk(Container)[1].symbol_table.lookup("bad_type")
    with pytest.raises(ParseError, match=message):
        LFRicKernelMetadata.create_from_psyir(symbol)


def test_declaration_errors():
    """Test errors found in complete language-level StructureTypes."""
    reader = FortranReader()
    root = reader.psyir_from_source(
        "module bad_mod\ntype :: bad_type\nend type bad_type\n"
        "end module bad_mod")
    symbol = root.walk(Container)[1].symbol_table.lookup("bad_type")
    with pytest.raises(ParseError, match=(
        r"Kernel metadata must extend 'kernel_type'\."
    )):
        LFRicKernelMetadata.create_from_psyir(symbol)

    root = reader.psyir_from_source(
        "module bad_mod\ntype, extends(kernel_type) :: bad_type\n"
        "integer :: operates_on = cell_column\nend type bad_type\n"
        "end module bad_mod")
    symbol = root.walk(Container)[1].symbol_table.lookup("bad_type")
    with pytest.raises(ParseError, match=(
        r"No meta_args found in kernel metadata 'bad_type'\."
    )):
        LFRicKernelMetadata.create_from_psyir(symbol)


@pytest.mark.parametrize("operators", [
    "gh_basis", "gh_diff_basis", "gh_basis, gh_diff_basis"])
def test_missing_evaluator_shape(operators):
    """Each request for basis functions requires an evaluator shape."""
    components = (
        f"type(func_type) :: meta_funcs(1) = (/ func_type(w1, {operators}) /)")
    message = (
        "In 'testkern_arg_type': A kernel requiring quadrature or an "
        "evaluator must also supply gh_shape, but this is missing for "
        "kernel 'testkern_arg_type'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel("arg_type(gh_field, gh_real, gh_inc, w1)",
                         components=components)


def test_invalid_evaluator_shape():
    """Report the kernel, invalid shape and all permitted alternatives."""
    message = (
        f"Invalid kernel metadata in 'testkern_arg_type': Expected evaluator "
        f"shape to be one of {LFRicConstants().VALID_EVALUATOR_SHAPES} but "
        f"found 'quadrature_wrong'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _evaluator_metadata(shape="quadrature_wrong", targets=())


def test_unneeded_evaluator_shape():
    """Explain why the requested quadrature shape is redundant."""
    message = (
        "In 'testkern_arg_type': Kernel specifies "
        "gh_shape=['gh_quadrature_xyoz'] but no basis or differential "
        "basis functions are required.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _argument_kernel(
            _FIELD_INC, components="integer :: gh_shape = gh_quadrature_XYoZ")


def _evaluator_metadata(access="gh_read", shape="gh_evaluator",
                        targets=("w0", "w1"), operator=False):
    """Parse explicit evaluator targets for fields and optional operators."""
    entries = ["arg_type(gh_field, gh_real, gh_inc, w0)",
               f"arg_type(gh_field, gh_real, {access}, w1)"]
    if operator:
        entries.append("arg_type(gh_operator, gh_real, gh_read, w2, w1)")
    components = ""
    if shape:
        components = f"""
    type(func_type) :: meta_funcs(2) = (/ &
      func_type(w0, gh_basis), func_type(w1, gh_diff_basis) /)
    integer :: gh_shape = {shape}
"""
    if targets:
        components += (
            f"    integer :: gh_evaluator_targets({len(targets)}) = "
            f"[{', '.join(targets)}]")
    return _argument_kernel(*entries, components=components).metadata


@pytest.mark.parametrize("access, shape, targets, operator", [
    ("gh_read", "gh_evaluator", ("w0", "w1"), False),
    ("gh_inc", "gh_evaluator", ("w0", "w1"), False),
    ("gh_inc", "gh_quadrature_xyoz", (), False),
    ("gh_read", "gh_evaluator", ("w0", "w2"), True),
])
def test_evaluator_targets(access, shape, targets, operator):
    """Keep explicit targets for multiple writes and operator spaces."""
    metadata = _evaluator_metadata(access, shape, targets, operator)
    assert metadata.shapes == (shape,)
    assert metadata.evaluator_targets == targets
    assert metadata.eval_targets == targets
    assert metadata.meta_args[1].access == access


@pytest.mark.parametrize("shape, reason", [
    ("gh_quadrature_xyoz", "gh_shape is ['gh_quadrature_xyoz']"),
    (None, "no basis or differential basis functions are required"),
])
def test_unneeded_evaluator_targets(shape, reason):
    """Explain why the supplied evaluator targets are unnecessary."""
    message = (
        f"In 'testkern_arg_type': The specified gh_evaluator_targets "
        f"['w0', 'w1'] require gh_shape=gh_evaluator but {reason}.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _evaluator_metadata(shape=shape)


@pytest.mark.parametrize("operator, spaces", [
    (False, ["w0", "w1"]), (True, ["w0", "w1", "w2"])])
def test_missing_evaluator_space(operator, spaces):
    """Report missing targets and available field and operator spaces."""
    message = (
        f"In 'testkern_arg_type': Evaluator targets are not present in "
        f"meta_args: ['w3']. Available spaces are {spaces}.")
    with pytest.raises(ParseError, match=re.escape(message)):
        _evaluator_metadata(targets=("w0", "w3"), operator=operator)


@pytest.mark.parametrize("declaration, message", [
    ("operates_on(2) = [cell_column, domain]",
     "operates_on must be a scalar."),
    ("gh_shape(2) = [gh_evaluator]",
     "Metadata component 'gh_shape' has extent 2 but its constructor "
     "contains 1 values."),
    ("gh_evaluator_targets = w0",
     "Metadata component 'gh_evaluator_targets' must be a rank-one array "
     "with known bounds."),
])
def test_metadata_component_shape(fortran_reader, declaration, message):
    """Reject incorrect component ranks and inconsistent array extents."""
    root = fortran_reader.psyir_from_source(f"""
        module test_mod
          type, extends(kernel_type) :: test_type
            type(arg_type) :: meta_args(1) = (/ {_FIELD_INC} /)
            integer :: {declaration}
          end type
        end module
    """)
    symbol = root.children[0].symbol_table.lookup("test_type")
    expected = f"In 'test_type': {message}"
    with pytest.raises(ParseError, match=re.escape(expected)):
        LFRicKernelMetadata.create_from_psyir(symbol)


def test_rich_metadata_parsing_and_evaluator_target():
    """Parse all optional arrays and infer an evaluator target from a write."""
    Config.get().api = "lfric"
    mdata_code = '''
module rich_mod
  type, extends(kernel_type) :: rich_type
    type(arg_type), dimension(1) :: meta_args = (/ &
      arg_type(gh_field, gh_real, gh_write, w0) /)
    type(func_type), dimension(1) :: meta_funcs = (/ &
      func_type(w0, gh_basis) /)
    type(reference_element_data_type), dimension(1) :: &
      meta_reference_element = (/ &
      reference_element_data_type(normals_to_horizontal_faces) /)
    type(mesh_data_type) :: meta_mesh(1) = (/ &
      mesh_data_type(adjacent_face) /)
    integer, dimension(2) :: gh_shape = (/ &
      gh_evaluator, gh_quadrature_xyoz /)
    integer :: operates_on = cell_column
  contains
    procedure, nopass :: code => rich_code
  end type rich_type
contains
  subroutine rich_code()
  end subroutine rich_code
end module rich_mod
'''
    kernel_metadata = FortranReader().psyir_from_source(mdata_code)
    ktype = Kernel.create_from_psyir(
        LFRicKernelMetadata, kernel_metadata).metadata

    assert ktype.shapes == ("gh_evaluator", "gh_quadrature_xyoz")
    assert ktype.eval_targets == ("w0",)
    assert len(ktype.meta_ref_element) == 1
    assert len(ktype.meta_mesh) == 1


def test_create_from_psyir_discovery_errors():
    """Test metadata discovery errors and module-name inference."""
    reader = FortranReader()
    with pytest.raises(TypeError, match=(
        r"Expected PSyIR Node but found 'str'\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, "not psyir")
    root = reader.psyir_from_source("subroutine code()\nend subroutine code")
    root.name = "kernel.f90"
    with pytest.raises(ParseError, match=(
        r"Expected exactly one kernel module\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, root)

    root = reader.psyir_from_source("module abc\nend module abc")
    with pytest.raises(ParseError, match=(
        r"Module name 'abc' does not have '_mod' as an "
        r"extension\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, root)
    root = reader.psyir_from_source("module kernel\nend module kernel")
    with pytest.raises(ParseError, match=(
        r"Module name 'kernel' does not have '_mod' as an "
        r"extension\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, root)
    root = reader.psyir_from_source("module kernel_mod\nend module kernel_mod")
    with pytest.raises(ParseError, match=(
        r"Kernel metadata 'kernel_type' or 'kernel' does not exist"
        r" or does not extend 'kernel_type'\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, root)

    two_modules = '''
module one_mod
  type, extends(kernel_type) :: common_type
  end type common_type
end module one_mod
module two_mod
  type, extends(kernel_type) :: common_type
  end type common_type
end module two_mod
'''
    root = reader.psyir_from_source(two_modules)
    with pytest.raises(ParseError, match=(
        r"Expected exactly one kernel module\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, root)


def test_missing_bound_procedure(fortran_reader):
    """Test that a named type-bound procedure must be implemented."""
    code = '''
module missing_mod
  type, extends(kernel_type) :: missing_type
    type(arg_type), dimension(1) :: meta_args = (/ &
      arg_type(gh_field, gh_real, gh_write, w0) /)
    integer :: operates_on = cell_column
  contains
    procedure, nopass :: code => absent_code
  end type missing_type
    end module missing_mod
'''
    psyir = fortran_reader.psyir_from_source(code)
    with pytest.raises(ParseError, match=(
        r"Kernel subroutine 'absent_code' not found\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, psyir)

    invalid = code.replace("gh_real", "invalid_datatype").replace(
        "absent_code", "present_code").replace(
            "end type missing_type", "end type missing_type\ncontains\n"
            "  subroutine present_code()\n  end subroutine present_code")
    invalid_psyir = fortran_reader.psyir_from_source(invalid)
    with pytest.raises(ParseError, match=(
        r"Invalid kernel metadata in 'missing_type': Invalid field metadata "
        r"in 'arg_type\(gh_field, invalid_datatype, gh_write, w0\)'\. "
        r"Expected field datatype descriptor \(argument 2 of arg_type\) "
        r"to be one of \[.*\] but found "
        r"'invalid_datatype'\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, invalid_psyir)


def test_generic_interface_procedure(fortran_reader):
    """Test resolution of multiple implementations through an interface."""
    code = '''
module generic_mod
  type, extends(kernel_type) :: generic_type
    type(arg_type), dimension(1) :: meta_args = (/ &
      arg_type(gh_field, gh_real, gh_write, w0) /)
    integer :: operates_on = cell_column
  end type generic_type
  interface generic_code
    module procedure code_one, code_two
  end interface generic_code
contains
  subroutine code_one()
  end subroutine code_one
  subroutine code_two()
  end subroutine code_two
end module generic_mod
'''
    psyir = fortran_reader.psyir_from_source(code)
    kernel = Kernel.create_from_psyir(LFRicKernelMetadata, psyir)
    assert kernel.procedure_name == "generic_code"
    assert len(kernel.procedures) == 2

    no_interface = code.replace(
        "  interface generic_code\n"
        "    module procedure code_one, code_two\n"
        "  end interface generic_code\n", "")
    no_interface_psyir = fortran_reader.psyir_from_source(no_interface)
    with pytest.raises(ParseError, match=(
        r"Kernel 'generic_type' requires exactly one generic interface when "
        r"it has no type-bound procedure\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, no_interface_psyir)

    missing_implementation = code.replace(
        "module procedure code_one, code_two",
        "module procedure code_one, absent_code").replace(
            "  subroutine code_two()\n  end subroutine code_two\n", "")
    missing_psyir = fortran_reader.psyir_from_source(missing_implementation)
    with pytest.raises(ParseError, match=(
        r"Not all procedures for interface 'generic_code' exist\."
    )):
        Kernel.create_from_psyir(LFRicKernelMetadata, missing_psyir)


@pytest.mark.parametrize("metadata_type, options", [
    (FieldArgMetadata, {}),
    (FieldVectorArgMetadata, {"vector_length": "2"}),
    (InterGridArgMetadata, {"mesh_arg": "gh_coarse"}),
    (InterGridVectorArgMetadata,
     {"mesh_arg": "gh_fine", "vector_length": "2"}),
])
@pytest.mark.parametrize("access", ["gh_write", "gh_inc"])
def test_stencil_access_direct_construction(metadata_type, options, access):
    """All field variants enforce read-only stencils outside the parser too."""
    argument = metadata_type(
        "GH_REAL", "GH_READ", "W0", stencil="X1D", **options)
    assert argument.access == "gh_read"
    assert argument.stencil == "x1d"

    entry = argument.fortran_string().replace("gh_read", access)
    message = (
        f"In the LFRic API a field with a stencil access must be read-only "
        f"('gh_read'), but found '{access}' in '{entry}'.")
    with pytest.raises(ParseError, match=re.escape(message)):
        metadata_type("gh_real", access, "w0", stencil="x1d", **options)


@pytest.mark.parametrize("operators, basis, diff_basis", [
    ("gh_basis", True, False),
    ("gh_diff_basis", False, True),
    ("gh_basis, gh_diff_basis", True, True),
    ("GH_DIFF_BASIS, GH_BASIS", True, True),
])
def test_meta_funcs_create_from_psyir(operators, basis, diff_basis):
    """Parse and round-trip each valid basis-function combination."""
    metadata = MetaFuncsArgMetadata.create_from_psyir(
        _expression(f"func_type(W0, {operators})"))
    assert metadata == MetaFuncsArgMetadata("w0", basis, diff_basis)
    assert repr(metadata) == (
        f"MetaFuncsArgMetadata(function_space='w0', basis_function={basis}, "
        f"diff_basis_function={diff_basis})")
    if not diff_basis:
        assert metadata.fortran_string() == "func_type(w0, gh_basis)"
    assert MetaFuncsArgMetadata.create_from_psyir(
        _expression(metadata.fortran_string())) == metadata


@pytest.mark.parametrize("metadata_type, options", [
    (FieldArgMetadata, {}),
    (FieldVectorArgMetadata, {"vector_length": "2"}),
])
@pytest.mark.parametrize("access", [
    "gh_write", "gh_inc", "gh_readwrite", "gh_readinc",
])
def test_read_only_space_direct_construction(metadata_type, options, access):
    """Ordinary fields reject writes to read-only spaces at construction."""
    form = r"gh_field\*2" if options else "gh_field"
    with pytest.raises(ParseError, match=(
        rf"arg_type\({form}, gh_real, {access}, wchi\) "
        rf"specifies writing to the read-only function space 'wchi'\."
    )):
        metadata_type("GH_REAL", access.upper(), "WCHI", **options)
    argument = metadata_type("GH_REAL", "GH_READ", "WCHI", **options)
    assert argument.function_space == "wchi"
    assert LFRicArgumentMetadata.create_from_psyir(
        _expression(argument.fortran_string())) == argument


@pytest.mark.parametrize("metadata_type, options", [
    (FieldArgMetadata, {}),
    (FieldVectorArgMetadata, {"vector_length": "2"}),
])
@pytest.mark.parametrize("space, access, operates_on, valid", [
    ("w0", "gh_inc", "cell_column", True),
    ("w0", "gh_readwrite", "cell_column", False),
    ("w0", "gh_inc", "dof", False),
    ("w0", "gh_readwrite", "dof", True),
    ("w3", "gh_readwrite", "cell_column", True),
    ("w3", "gh_inc", "cell_column", False),
])
def test_field_validate_access(metadata_type, options, space, access,
                               operates_on, valid):
    """Field access validation uses the supplied kernel iteration space."""
    argument = metadata_type("gh_real", access, space, **options)
    if valid:
        argument.validate_access(operates_on)
    else:
        with pytest.raises(ParseError, match=(
            r"For a kernel operating on '.*', fields on function space '.*' "
            r"\(treated as .*\) must have one of the following accesses "
            r"\[.*\] but found '.*' in '"
        )):
            argument.validate_access(operates_on)


@pytest.mark.parametrize("metadata_type, options", [
    (InterGridArgMetadata, {}),
    (InterGridVectorArgMetadata, {"vector_length": "2"}),
])
def test_intergrid_access_validation_scope(metadata_type, options):
    """Ordinary-field access restrictions remain excluded for inter-grid."""
    arguments = [
        metadata_type("gh_real", "gh_write", "wchi", "gh_coarse", **options),
        metadata_type("gh_real", "gh_readwrite", "w0", "gh_fine", **options),
    ]
    assert _kernel_metadata(arguments).is_intergrid


def test_domain_error_contains_argument():
    """Domain validation identifies the invalid argument in Fortran syntax."""
    with pytest.raises(ParseError, match=(
        r"Domain kernels may only contain scalar or field arguments, but "
        r"found: 'arg_type\(gh_operator, gh_real, gh_read, w0, w1\)'\."
    )):
        LFRicKernelMetadata(
            operates_on="domain", name="bad_type",
            meta_args=[OperatorArgMetadata("gh_real", "gh_read", "w0", "w1")])


def test_constructor_error_contains_fortran():
    """Constructor diagnostics include source syntax without changing PSyIR."""
    node = _expression("arg_type(gh_field+2, gh_real, gh_read, w0)")
    original = node.copy()
    with pytest.raises(ParseError, match=(
        r"Field vectors must use multiplication syntax "
        r"'gh_field\*n', but found: '"
    )) as err:
        LFRicArgumentMetadata.create_from_psyir(node)
    assert f"'{node.debug_string()}'" in str(err.value)
    assert node == original
    assert node.parent is None
