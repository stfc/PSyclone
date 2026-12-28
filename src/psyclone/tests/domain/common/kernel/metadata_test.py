# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council.
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Tests for common kernel metadata support."""

import pytest

from psyclone.domain.common.kernel import KernelMetadata
from psyclone.domain.gocean.kernel import GOceanKernelMetadata
from psyclone.domain.lfric.kernel import LFRicKernelMetadata
from psyclone.parse.utils import ParseError
from psyclone.psyir.nodes import Literal
from psyclone.psyir.symbols import ArrayType, DataSymbol, ScalarType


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
