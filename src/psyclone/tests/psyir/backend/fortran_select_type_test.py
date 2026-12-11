# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Contains the tests for the fortran backend that correspond to
select type and type guard nodes.'''



from psyclone.psyir.frontend.fortran import FortranReader
from psyclone.tests.utilities import Compile


def test_select_type_output(fortran_reader, fortran_writer, tmpdir):
    '''Tests that select type output is as expected.'''
    code = """subroutine test(i)
    use some_mod

    class(*), allocatable :: i

    select type(i)
        type is(integer)
           call a()
        class is(some_class)
           call b()
        class default
           call c()
    end select
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    result = fortran_writer(psyir)
    correct = """subroutine test(i)
  use some_mod
  class(*), allocatable :: i

  select type(i)
    type is(integer)
      call a()
    class is(some_class)
      call b()
    class default
      call c()
  end select

end subroutine test"""
    assert correct in result
    assert Compile(tmpdir).string_compiles(result)


def test_select_type_comments(fortran_writer, tmpdir):
    '''Tests that comments are correctly output on select type.'''
    code = """subroutine test(i)
    use some_mod

    class(*), allocatable :: i

    ! before select type
    select type(i) ! inline on select type
        ! before first type guard
        type is(integer)
            !before call in type guard
           call a()
        !before second type guard
        class is(some_class)
           call b()
        class default
           call c()
    end select
    end subroutine"""
    fortran_reader = FortranReader(ignore_comments=False)
    psyir = fortran_reader.psyir_from_source(code)
    result = fortran_writer(psyir)
    correct = """subroutine test(i)
  use some_mod
  class(*), allocatable :: i

  ! before select type
  select type(i)
    ! inline on select type
    ! before first type guard
    type is(integer)
      ! before call in type guard
      call a()
    ! before second type guard
    class is(some_class)
      call b()
    class default
      call c()
  end select

end subroutine test"""
    assert correct in result
