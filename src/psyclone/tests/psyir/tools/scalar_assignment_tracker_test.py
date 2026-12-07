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

'''Tests for the ScalarAssignmentTracker class.'''

from psyclone.core import Signature
from psyclone.psyir.nodes import Assignment, Loop, Routine
from psyclone.psyir.tools.scalar_assignment_tracker import (
    ScalarAssignmentTracker, ScalarKind, ScalarVersionFactory, scalar_kind,
    scalar_assignment_target, written_scalars)


class _TestFactory(ScalarVersionFactory):
    '''Simple factory used to test the tracker without depending on Z3 or
    PSyIR symbols.'''

    def initial(self, signature, kind):
        return f"initial:{signature}:{kind.value}"

    def on_assignment(self, signature, rhs_value, kind):
        return f"assignment:{signature}:{rhs_value}:{kind.value}"

    def on_kill(self, signature, kind):
        return f"kill:{signature}:{kind.value}"


def test_scalar_kind(fortran_reader):
    '''Test the scalar_kind helper.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub()
          integer :: i
          logical :: flag
          real :: value
        end subroutine sub
        ''')
    symbols = psyir.walk(Routine)[0].symbol_table
    assert scalar_kind(symbols.lookup("i").datatype) == ScalarKind.INTEGER
    assert scalar_kind(symbols.lookup("flag").datatype) == ScalarKind.LOGICAL
    assert scalar_kind(symbols.lookup("value").datatype) is None


def test_tracker_versions():
    '''Test creating, killing and restoring versions.'''
    tracker = ScalarAssignmentTracker(_TestFactory())
    sig = Signature("x")

    assert tracker.current(sig, ScalarKind.INTEGER) == \
        "initial:x:integer"
    value = tracker.assign(sig, "rhs", ScalarKind.INTEGER)
    assert value == "assignment:x:rhs:integer"
    assert tracker.current(sig, ScalarKind.INTEGER) == value

    tracker.save()
    tracker.kill(sig, ScalarKind.INTEGER)
    assert tracker.current(sig, ScalarKind.INTEGER) == "kill:x:integer"
    tracker.restore()
    assert tracker.current(sig, ScalarKind.INTEGER) == value

    tracker.bind(sig, "bound", ScalarKind.INTEGER)
    assert tracker.current(sig, ScalarKind.INTEGER) == "bound"
    snapshot = tracker.snapshot()
    tracker.kill(sig, ScalarKind.INTEGER)
    tracker.restore_snapshot(snapshot)
    assert tracker.current(sig, ScalarKind.INTEGER) == "bound"
    assert list(tracker.items()) == [
        (sig, (ScalarKind.INTEGER, "bound"))]


def test_tracker_kill_all_written(fortran_reader):
    '''Test that kill_all_written kills scalar variables written in a
    statement but leaves read-only variables alone.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(a, b)
          integer, intent(inout) :: a
          integer, intent(in) :: b
          a = b + 1
        end subroutine sub
        ''')
    assignment = psyir.walk(Assignment)[0]
    tracker = ScalarAssignmentTracker(_TestFactory())
    tracker.bind(Signature("a"), "old_a", ScalarKind.INTEGER)
    tracker.bind(Signature("b"), "old_b", ScalarKind.INTEGER)
    tracker.kill_all_written(assignment)
    assert tracker.current(Signature("a"), ScalarKind.INTEGER) == \
        "kill:a:integer"
    assert tracker.current(Signature("b"), ScalarKind.INTEGER) == "old_b"


def test_scalar_assignment_target(fortran_reader):
    '''Test the scalar_assignment_target() helper.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(arr, flag, n)
          integer, intent(inout) :: arr(10)
          integer, intent(inout) :: n
          logical, intent(inout) :: flag
          real :: value
          n = 1
          flag = .true.
          value = 1.0
          arr(1) = 2
          arr = 0
        end subroutine sub
        ''')
    results = [scalar_assignment_target(assignment)
               for assignment in psyir.walk(Assignment)]
    assert results == [
        (Signature("n"), ScalarKind.INTEGER),
        (Signature("flag"), ScalarKind.LOGICAL),
        None,   # real scalar is not supported
        None,   # array element
        None,   # whole-array assignment
    ]


def test_scalar_assignment_target_structure(fortran_reader):
    '''Test that a structure-member assignment is not a supported target.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(a)
          type(my_type) :: a
          a%b = 1
        end subroutine sub
        ''')
    assignment = psyir.walk(Assignment)[0]
    assert scalar_assignment_target(assignment) is None


def test_written_scalars(fortran_reader):
    '''Test the written_scalars() helper, including loop variables and
    structure accesses.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(arr, a, b, c)
          integer, intent(inout) :: arr(10)
          integer, intent(in) :: a
          integer, intent(inout) :: b
          logical, intent(inout) :: c
          type(my_type) :: s
          integer :: i, j
          do i = 1, 10
            do j = 1, 10
              b = a
              c = .true.
              arr(i) = b
              s%m = 1
            end do
          end do
        end subroutine sub
        ''')
    loop = psyir.walk(Loop)[0]
    result = written_scalars(loop)
    # Loop variables are reported as integer writes by default.
    assert (Signature("i"), ScalarKind.INTEGER) in result
    assert (Signature("j"), ScalarKind.INTEGER) in result
    assert (Signature("b"), ScalarKind.INTEGER) in result
    assert (Signature("c"), ScalarKind.LOGICAL) in result
    # Arrays and array elements are not scalars.
    assert all(sig != Signature("arr") for sig, _ in result)
    # Read-only variables are not reported.
    assert all(sig != Signature("a") for sig, _ in result)
    # Each variable is reported at most once.
    assert len(result) == len(set(result))

    without_loops = written_scalars(loop, include_loop_vars=False)
    assert all(sig not in (Signature("i"), Signature("j"))
               for sig, _ in without_loops)
    assert (Signature("b"), ScalarKind.INTEGER) in without_loops


def test_written_scalars_cached_accesses(fortran_reader):
    '''Test that written_scalars() can reuse pre-computed access
    information.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(a, b)
          integer, intent(inout) :: a
          integer, intent(in) :: b
          a = b + 1
        end subroutine sub
        ''')
    assignment = psyir.walk(Assignment)[0]
    var_accesses = assignment.reference_accesses()
    assert written_scalars(assignment, var_accesses=var_accesses) == \
        [(Signature("a"), ScalarKind.INTEGER)]


def test_kill_all_written_array_intrins(fortran_reader):
    '''Test that writing a whole array also kills the synthetic variables
    holding the results of intrinsics applied to that array, and that writing
    a single element does not.'''
    psyir = fortran_reader.psyir_from_source('''
        subroutine sub(arr, other, b)
          integer, intent(inout) :: arr(10)
          integer, intent(inout) :: other(10)
          integer, intent(in) :: b
          arr(b) = 1
          other = 0
        end subroutine sub
        ''')
    (element_write, whole_write) = psyir.walk(Assignment)
    tracker = ScalarAssignmentTracker(_TestFactory())
    tracker.bind(Signature("#size_arr_1"), "size", ScalarKind.INTEGER)
    tracker.bind(Signature("#size_other_1"), "other", ScalarKind.INTEGER)
    intr = {"arr": {"#size_arr_1"}, "other": {"#size_other_1"}}

    # Writing a single element of 'arr' leaves its size unchanged.
    tracker.kill_all_written(element_write, intr)
    assert tracker.current(Signature("#size_arr_1"),
                           ScalarKind.INTEGER) == "size"

    # Writing the whole of 'other' kills its size.
    tracker.kill_all_written(whole_write, intr)
    assert tracker.current(Signature("#size_other_1"),
                           ScalarKind.INTEGER) == \
        "kill:#size_other_1:integer"
