# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Tests for the NEMO example script's GPU column transformations.'''

import runpy

import pytest

from psyclone.psyir.nodes import Loop, OMPTargetDirective, Routine
from psyclone.psyir.transformations import OMPLoopTrans, OMPTargetTrans
from psyclone.tests.utilities import get_examples_path


@pytest.fixture
def nemo_utils(monkeypatch):
    '''Load the example with reproducible GPU transformations enabled.'''
    monkeypatch.setenv("PARALLEL_DIRECTIVES", "omp_offloading+omp_threading")
    monkeypatch.setenv("REPRODUCIBLE", "1")
    return runpy.run_path(get_examples_path("nemo/scripts/utils.py"))


def offload_columns(nemo_utils, routine):
    '''Apply the same loop transformations as the NEMO GPU script.'''
    nemo_utils["normalise_loops"](
        routine, hoist_local_arrays=False, increase_array_ranks=True)
    loop_trans = OMPLoopTrans(omp_schedule="none")
    loop_trans.omp_directive = "teamsloop"
    nemo_utils["insert_explicit_loop_parallelism"](
        routine, region_directive_trans=OMPTargetTrans(),
        loop_directive_trans=loop_trans, uniform_intrinsics_only=True)


@pytest.mark.parametrize("name", ["p4z_goc_lab", "p4z_poc_lab"])
def test_particle_columns(nemo_utils, fortran_reader, fortran_writer, name):
    '''Preserve the recurrence and move bounds queries to dimension three.'''
    routine = fortran_reader.psyir_from_source(f"""
        subroutine {name}(a, b, n)
          integer :: ji, jj, jk, n
          real :: a(0:5,2:7,n), b(n), alpham1(n)
          do jj = 2, 7
            do ji = 0, 5
              alpham1(:) = b(:)
              do jk = 2, n
                alpham1(jk) = alpham1(jk-1) + a(ji,jj,jk)
                a(ji,jj,jk) = alpham1(jk)
              end do
            end do
          end do
        end subroutine
    """).walk(Routine)[0]
    offload_columns(nemo_utils, routine)
    targets = routine.walk(OMPTargetDirective)
    assert len(targets) == 1
    assert targets[0].walk(Loop)[0].variable.name == "jj"
    code = fortran_writer(routine)
    assert "dimension(0:5,2:7,n) :: alpham1" in code
    assert "UBOUND(alpham1, dim=3)" in code
    assert "alpham1(ji,jj,jk - 1)" in code
    assert "teams loop collapse(2)" in code


@pytest.mark.parametrize("expanded", [False, True])
def test_sink_columns(nemo_utils, fortran_reader, fortran_writer, expanded):
    '''Handle both versions of the scratch arrays and the kiter conversion.'''
    prefix = "ji,jj," if expanded else ""
    shape = "n,n,n" if expanded else "n"
    routine = fortran_reader.psyir_from_source(f"""
        subroutine trc_sink2_mus(a, kiter, rsfact, n)
          integer, parameter :: wp = 8
          integer :: ji, jj, jk, n, kiter(n,n)
          real(wp) :: a(n,n,n), rsfact, zstep
          real(wp), dimension({shape}) :: zakz, ztrb, zsinking
          do jj = 1, n
            do ji = 1, n
              zstep = rsfact / real(kiter(ji,jj),wp) / 2.
              do jk = 1, n
                zakz({prefix}jk) = a(ji,jj,jk)
                ztrb({prefix}jk) = zakz({prefix}jk) * zstep
                zsinking({prefix}jk) = ztrb({prefix}jk)
                a(ji,jj,jk) = zsinking({prefix}jk)
              end do
            end do
          end do
        end subroutine
    """).walk(Routine)[0]
    offload_columns(nemo_utils, routine)
    for name in ("zakz", "ztrb", "zsinking"):
        assert len(routine.symbol_table.lookup(name).shape) == 3
    assert len(routine.walk(OMPTargetDirective)) == 1
    code = fortran_writer(routine)
    assert "rsfact / kiter(ji,jj) / 2." in code
    assert "zsinking(ji,jj,jk) = ztrb(ji,jj,jk)" in code
    assert "teams loop collapse(2)" in code


def test_column_fallback(nemo_utils, fortran_reader):
    '''A dependency between columns must not cause per-column launches.'''
    routine = fortran_reader.psyir_from_source("""
        subroutine p4z_goc_lab(a, n)
          integer :: ji, jj, jk, n
          real :: a(n,n,n), alpham1(n)
          alpham1(1) = 1.0
          do jj = 2, n
            do ji = 1, n
              do jk = 1, n
                a(ji,jj,jk) = a(ji,jj-1,jk) + alpham1(1)
              end do
            end do
          end do
        end subroutine
    """).walk(Routine)[0]
    offload_columns(nemo_utils, routine)
    assert len(routine.symbol_table.lookup("alpham1").shape) == 1
    assert not routine.walk(OMPTargetDirective)


@pytest.mark.parametrize("directives", ["omp_threading", "omp_offloading"])
def test_sink_precision(nemo_utils, fortran_reader, fortran_writer,
                        monkeypatch, directives):
    '''Preserve explicit conversions of a different kind and CPU storage.'''
    monkeypatch.setenv("PARALLEL_DIRECTIVES", directives)
    routine = fortran_reader.psyir_from_source("""
        subroutine trc_sink2_mus(a, kiter, rsfact, n)
          integer :: ji, jj, n, kiter(n,n)
          real(8) :: a(n,n), rsfact, zakz(n), ztrb(n), zsinking(n)
          do jj = 1, n
            do ji = 1, n
              zakz(1) = rsfact / real(kiter(ji,jj),4)
              ztrb(1) = zakz(1)
              zsinking(1) = ztrb(1)
              a(ji,jj) = zsinking(1)
            end do
          end do
        end subroutine
    """).walk(Routine)[0]
    nemo_utils["increase_rank_and_reorder_nemov5_loops"](routine)
    assert "rsfact / REAL(kiter(ji,jj), kind=4)" in fortran_writer(routine)
    rank = 1 if directives == "omp_threading" else 3
    assert len(routine.symbol_table.lookup("zakz").shape) == rank


def test_invalid_outer_dimension(nemo_utils, fortran_reader, fortran_writer):
    '''Reject an existing jj subscript before adding a ji dimension.'''
    routine = fortran_reader.psyir_from_source("""
        subroutine p4z_goc_lab(a, n)
          integer :: ji, jj, n
          real :: a(n,n), alpham1(n)
          do jj = 1, n
            do ji = 1, n
              alpham1(jj) = a(ji,jj)
              a(ji,jj) = alpham1(jj)
            end do
          end do
        end subroutine
    """).walk(Routine)[0]
    original = fortran_writer(routine)
    nemo_utils["increase_rank_and_reorder_nemov5_loops"](routine)
    assert fortran_writer(routine) == original


def test_horizontal_sum(nemo_utils, fortran_reader):
    '''Keep horizontal parallelism inside a sequential vertical sum.'''
    routine = fortran_reader.psyir_from_source("""
        subroutine p4z_poc_lab(a, total, n)
          integer :: ji, jj, jk, n
          real :: a(n,n,n), total(n,n)
          do jk = 1, n
            do jj = 1, n
              do ji = 1, n
                total(ji,jj) = total(ji,jj) + a(ji,jj,jk)
              end do
            end do
          end do
        end subroutine
    """).walk(Routine)[0]
    offload_columns(nemo_utils, routine)
    targets = routine.walk(OMPTargetDirective)
    assert len(targets) == 1
    assert targets[0].ancestor(Loop).variable.name == "jk"
    assert targets[0].walk(Loop)[0].variable.name == "jj"


def test_small_box_copy(nemo_utils, fortran_reader):
    '''Do not generate a separate GPU target for each small box copy.'''
    routine = fortran_reader.psyir_from_source("""
        subroutine sum3x3_3d(p3d)
          real :: p3d(3,3,1)
          p3d(:,:,1) = 0.0
        end subroutine
    """).walk(Routine)[0]
    offload_columns(nemo_utils, routine)
    assert routine.walk(Loop)
    assert not routine.walk(OMPTargetDirective)
