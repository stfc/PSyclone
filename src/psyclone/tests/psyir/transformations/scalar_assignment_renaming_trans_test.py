# -----------------------------------------------------------------------------
# BSD 3-Clause License
#
# Copyright (c) 2026, University of Cambridge, UK.
# All rights reserved.
#
# Redistribution and use in source and binary forms, with or without
# modification, are permitted provided that the following conditions are met:
#
# * Redistributions of source code must retain the above copyright notice, this
#   list of conditions and the following disclaimer.
#
# * Redistributions in binary form must reproduce the above copyright notice,
#   this list of conditions and the following disclaimer in the documentation
#   and/or other materials provided with the distribution.
#
# * Neither the name of the copyright holder nor the names of its
#   contributors may be used to endorse or promote products derived from
#   this software without specific prior written permission.
#
# THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS
# "AS IS" AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT
# LIMITED TO, THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS
# FOR A PARTICULAR PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL THE
# COPYRIGHT HOLDER OR CONTRIBUTORS BE LIABLE FOR ANY DIRECT, INDIRECT,
# INCIDENTAL, SPECIAL, EXEMPLARY, OR CONSEQUENTIAL DAMAGES (INCLUDING,
# BUT NOT LIMITED TO, PROCUREMENT OF SUBSTITUTE GOODS OR SERVICES;
# LOSS OF USE, DATA, OR PROFITS; OR BUSINESS INTERRUPTION) HOWEVER
# CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN CONTRACT, STRICT
# LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE) ARISING IN
# ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE
# POSSIBILITY OF SUCH DAMAGE.
# -----------------------------------------------------------------------------
# Author: M. Naylor, University of Cambridge, UK
# -----------------------------------------------------------------------------

'''Tests for the ScalarAssignmentRenamingTrans transformation.'''

import pytest

from psyclone.psyir.nodes import (
    Assignment, IfBlock, Loop, Return, Routine)
from psyclone.psyir.transformations import (
    ScalarAssignmentRenamingTrans, TransformationError)


def _apply(fortran_reader, fortran_writer, code):
    '''Apply the transformation and return the generated Fortran.'''
    psyir = fortran_reader.psyir_from_source(code)
    ScalarAssignmentRenamingTrans().apply(psyir.walk(Routine)[0])
    return fortran_writer(psyir)


def test_straight_line(fortran_reader, fortran_writer):
    '''Test repeated assignments to the same scalar variable.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub()
          integer :: x
          x = 1
          x = x + 1
          x = x * 2
        end subroutine sub
        ''')
    assert "x_v1 = 1" in code
    assert "x_v2 = x_v1 + 1" in code
    assert "x_v3 = x_v2 * 2" in code


def test_logical_assignment(fortran_reader, fortran_writer):
    '''Test that logical scalar assignments are renamed.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(flag)
          logical, intent(out) :: flag
          flag = .true.
          flag = .not. flag
        end subroutine sub
        ''')
    assert "flag_v1 = .true." in code
    assert "flag_v2 = .NOT.flag_v1" in code
    assert "flag = flag_v2" in code


def test_if_merge(fortran_reader, fortran_writer):
    '''Test that copies are inserted at an if/else join.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(n, result)
          integer, intent(in) :: n
          integer, intent(out) :: result
          integer :: tmp
          tmp = 0
          if (n > 0) then
            tmp = 1
          else
            tmp = 2
          end if
          result = tmp
        end subroutine sub
        ''')
    assert "tmp_v1 = 0" in code
    assert "tmp_v2 = 1" in code
    assert "tmp_v3 = 2" in code
    # A merge variable is written in both branches.
    assert "tmp_v4 = tmp_v2" in code
    assert "tmp_v4 = tmp_v3" in code
    assert "result_v1 = tmp_v4" in code
    assert "result = result_v1" in code


def test_if_without_else(fortran_reader, fortran_writer):
    '''Test that an else branch is created when needed for a merge.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(n, result)
          integer, intent(in) :: n
          integer, intent(out) :: result
          integer :: tmp
          tmp = 0
          if (n > 0) then
            tmp = 1
          end if
          result = tmp
        end subroutine sub
        ''')
    assert "tmp_v1 = 0" in code
    assert "tmp_v2 = 1" in code
    assert "tmp_v3 = tmp_v2" in code
    assert "tmp_v3 = tmp_v1" in code
    assert "result_v1 = tmp_v3" in code
    assert "result = result_v1" in code


def test_loop_private_scalar(fortran_reader, fortran_writer):
    '''Test a loop whose scalar temporary is private to each iteration.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(n, arr)
          integer, intent(in) :: n
          integer, intent(inout) :: arr(n)
          integer :: i, tmp
          do i = 1, n
            tmp = i
            tmp = tmp + 1
            arr(i) = tmp
          end do
        end subroutine sub
        ''')
    assert "tmp_v1 = tmp" in code
    assert "tmp_v2 = i" in code
    assert "tmp_v3 = tmp_v2 + 1" in code
    assert "arr(i) = tmp_v3" in code
    assert "tmp_v1 = tmp_v3" in code


def test_array_accesses_are_not_renamed(fortran_reader, fortran_writer):
    '''Test that assignments to array elements and whole arrays are left
    alone and do not cause spurious copies of the array.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(arr, n)
          integer, intent(inout) :: arr(10)
          integer, intent(in) :: n
          call modify(arr)
          arr(n) = 1
          arr = 0
        end subroutine sub
        ''')
    assert "arr(n) = 1" in code
    assert "arr = 0" in code
    # No spurious copy of the array should be introduced.
    assert "arr_v" not in code


def test_call_writes(fortran_reader, fortran_writer):
    '''Test that a call which may write a scalar argument is handled.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(x)
          integer, intent(inout) :: x
          x = 1
          call modify(x)
          x = x + 1
        end subroutine sub
        ''')
    assert "x_v1 = 1" in code
    assert "call modify(x_v1)" in code
    assert "x_v2 = x_v1" in code
    assert "x_v3 = x_v2 + 1" in code
    assert "x = x_v3" in code


def test_argument_copy_back(fortran_reader, fortran_writer):
    '''Test that an argument is updated with its final version.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(x)
          integer, intent(inout) :: x
          x = 1
          x = x + 1
        end subroutine sub
        ''')
    assert "x_v1 = 1" in code
    assert "x_v2 = x_v1 + 1" in code
    assert "x = x_v2" in code


def test_validation(fortran_reader):
    '''Test that invalid targets and unsupported code are rejected.'''
    trans = ScalarAssignmentRenamingTrans()
    container = fortran_reader.psyir_from_source(
        "subroutine sub()\nend subroutine sub\n")
    with pytest.raises(TransformationError) as err:
        trans.apply(container)
    assert "can only be applied to 'Routine' nodes" in str(err.value)

    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(x)
          integer, intent(inout) :: x
          x = 1
        end subroutine sub
        ''')
    routine = psyir.walk(Routine)[0]
    routine.children.append(Return())
    with pytest.raises(TransformationError) as err:
        trans.apply(routine)
    assert "'Return' statements are not supported" in str(err.value)

    psyir = fortran_reader.psyir_from_source('''
        subroutine sub()
          write(*,*) "hello"
        end subroutine sub
        ''')
    with pytest.raises(TransformationError) as err:
        trans.apply(psyir.walk(Routine)[0])
    assert "CodeBlocks are not supported" in str(err.value)


def test_loop_carried_scalar(fortran_reader, fortran_writer):
    '''Test a loop-carried scalar variable.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(n, x)
          integer, intent(in) :: n
          integer, intent(inout) :: x
          integer :: i
          do i = 1, n
            x = x + 1
          end do
        end subroutine sub
        ''')
    assert "x_v1 = x" in code
    assert "x_v2 = x_v1 + 1" in code
    assert "x_v1 = x_v2" in code
    assert "x = x_v1" in code


def test_while_loop_carried_scalar(fortran_reader, fortran_writer):
    '''Test a loop-carried scalar used in a while-loop condition.'''
    code = _apply(fortran_reader, fortran_writer, '''
        subroutine sub(n, x)
          integer, intent(in) :: n
          integer, intent(inout) :: x
          do while (x < n)
            x = x + 1
          end do
        end subroutine sub
        ''')
    assert "x_v1 = x" in code
    assert "do while (x_v1 < n)" in code
    assert "x_v2 = x_v1 + 1" in code
    assert "x_v1 = x_v2" in code
    assert "x = x_v1" in code


def test_nodes_remain_valid(fortran_reader):
    '''Test that the transformed PSyIR still has valid structure.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(n, result)
          integer, intent(in) :: n
          integer, intent(out) :: result
          integer :: i, tmp
          tmp = 0
          do i = 1, n
            if (i > 1) then
              tmp = i
            end if
          end do
          result = tmp
        end subroutine sub
        ''')
    routine = psyir.walk(Routine)[0]
    ScalarAssignmentRenamingTrans().apply(routine)
    assert routine.walk(Loop)
    assert routine.walk(IfBlock)
    for assignment in routine.walk(Assignment):
        assert assignment.parent is not None
