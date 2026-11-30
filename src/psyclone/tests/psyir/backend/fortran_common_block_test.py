# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Performs pytest tests on PSyIR Fortran Backend for CommonBlocks '''

from textwrap import dedent

import pytest

from psyclone.psyir.backend.visitor import VisitorError
from psyclone.psyir.nodes import IfBlock, Routine
from psyclone.psyir.symbols import (
    CommonBlockInterface, DataSymbol, ScalarType)
from psyclone.tests.utilities import Compile


def test_fw_common_blocks(fortran_reader, fortran_writer, tmpdir):
    '''Test that declarations with common blocks are maintained in the
    generated Fortran. Note that some declarations are purposely out of order
    but the common block symbol sequence should remain the same.

    '''
    # Generate PSyIR from Fortran code.
    code = (
        "module test\n"
        "  contains\n"
        "  subroutine sub()\n"
        "    integer :: c, b, a\n"
        "    real :: d, e, f\n"
        "    common /name1/ a, b\n"
        "    common /name1/ c /name2/ d\n"
        "    common e, f\n"
        "  end subroutine sub\n"
        "end module test\n")
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]

    assert routine.symbol_table.lookup("a").is_commonblock  # Sanity check

    code = fortran_writer(routine)
    assert code == dedent("""\
    subroutine sub()
      integer :: a
      integer :: b
      integer :: c
      real :: d
      real :: e
      real :: f
      common // e, f
      common /name1/ a, b, c
      common /name2/ d


    end subroutine sub
    """)
    assert Compile(tmpdir).string_compiles(fortran_writer(psyir))


def test_fw_common_block_duplicate_positions(fortran_writer):
    '''Test that the backend is case-insensitibe to common block names and
    duplicate positions within one common block are rejected.'''
    routine = Routine.create("sub")
    routine.symbol_table.add(DataSymbol(
        "var1", ScalarType.integer_type(),
        interface=CommonBlockInterface("somegroup", 0)))
    routine.symbol_table.add(DataSymbol(
        "var2", ScalarType.integer_type(),
        interface=CommonBlockInterface("SOMEGROUP", 0)))

    with pytest.raises(VisitorError) as err:
        _ = fortran_writer(routine)

    assert ("common block 'somegroup' has symbols with duplicate positions: "
            "[0, 0]." in str(err.value).lower())


@pytest.mark.parametrize("inner_name", ["same_name", "diff_name"])
def test_fw_common_block_identical_nested_scopes(
        fortran_reader, fortran_writer, tmp_path, inner_name):
    '''Check that identical parameters and COMMON-block variables in nested
    scopes are emitted only once and produce valid Fortran.

    The Routine is the outer Schedule and the body of the IfBlock provides the
    nested Schedule.
    '''
    psyir = fortran_reader.psyir_from_source(f"""
subroutine test()
  integer, parameter :: a = 3
  real :: same_name
  common /blk/ same_name
  if (.true.) then
    same_name = a
  end if
end subroutine
subroutine inner()
  integer, parameter :: a = 3
  ! Declare a second symbol that accesses the same COMMON block variable.
  real :: {inner_name}
  common /blk/ {inner_name}
  {inner_name} = a
end subroutine
""")
    routine, inner = psyir.walk(Routine)
    # Fortran IF bodies cannot declare local symbols. Move the parsed inner
    # declarations and assignment into the body to create a nested PSyIR scope.
    ifblock = routine.walk(IfBlock)[0]
    inner_table = ifblock.if_body.symbol_table
    for symbol in inner.symbol_table.symbols:
        inner_table.add(symbol)
    ifblock.if_body.children[0].replace_with(inner.children[0].detach())

    code = fortran_writer(routine)
    assert code.count("integer, parameter :: a = 3") == 1
    assert "a_1" not in code
    assert code.count("real ::") == 1
    # 'same_name' is deduplicated
    assert code.count("common /blk/ same_name") == 1
    assert "same_name = a" in code
    # 'diff_name' is removed, as it is equivalent to 'same_name'
    assert "diff_name" not in code
    assert Compile(tmp_path).string_compiles(code)
