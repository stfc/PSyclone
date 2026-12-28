# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2018-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Tests for the gen_kernel_stub module. '''

import os
import re

import pytest

from psyclone.errors import GenerationError
from psyclone.gen_kernel_stub import generate
from psyclone.parse.utils import ParseError

BASE_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                         "test_files", "lfric")


def test_invalid_stub_inputs():
    """Report missing files, unsupported APIs and non-Fortran input."""
    with pytest.raises(OSError, match=(
        r"Kernel stub generator: File '/does_not_exist' not found\."
    )):
        generate("/does_not_exist", api="lfric")
    with pytest.raises(GenerationError, match=(
        r"Kernel stub generator: Unsupported API 'invalid' specified\. "
        r"Supported APIs are lfric\."
    )):
        generate("filename", api="invalid")
    message = ("Kernel stub generator: Code appears to be invalid Fortran "
               f"in '{__file__}'")
    with pytest.raises(ParseError, match=re.escape(message)):
        generate(__file__, api="lfric")


def test_invalid_fortran():
    """Keep the filename and parser location for an invalid statement."""
    path = os.path.join(BASE_PATH, "testkern_invalid_fortran_mod.f90")
    message = ("Kernel stub generator: Code appears to be invalid Fortran "
               f"in '{path}'")
    with pytest.raises(ParseError, match=re.escape(message)) as err:
        generate(path, api="lfric")
    assert "at line 26\n>>>   contain" in str(err.value)


@pytest.mark.parametrize("filename, reason", [
    ("1_single_invoke.f90", "Expected exactly one kernel module."),
    ("testkern_short_name_mod.f90",
     "Module name 'jo' does not have '_mod' as an extension."),
    ("testkern_wrong_mod_name.F90",
     "Module name 'testkern' does not have '_mod' as an extension."),
    ("testkern_no_datatype_mod.f90",
     "Kernel metadata 'testkern_no_datatype_type' or 'testkern_no_datatype' "
     "does not exist or does not extend 'kernel_type'."),
])
def test_invalid_kernel(filename, reason):
    """Distinguish kernel discovery errors from invalid Fortran syntax."""
    path = os.path.join(BASE_PATH, filename)
    message = f"Kernel stub generator: Invalid kernel in '{path}'. {reason}"
    with pytest.raises(ParseError, match=re.escape(message)):
        generate(path, api="lfric")


def test_gen_success():
    ''' Test for successful completion of the generate() function. '''
    stub_string = generate(os.path.join(BASE_PATH, "testkern_mod.F90"),
                           api="lfric")
    assert isinstance(stub_string, str)
