# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Performs pytest tests on the support for OpenACC directives in the
   psyclone.psyir.backend.fortran and c modules. '''

import pytest

from psyclone.psyir.backend.fortran import FortranWriter
from psyclone.psyir.nodes import Assignment, Directive, Loop, Schedule
from psyclone.psyir.transformations import ACCKernelsTrans
from psyclone.psyir.transformations.acc_loop_trans import ACCLoopTrans
from psyclone.tests.utilities import get_invoke
from psyclone.transformations import ACCDataTrans, ACCParallelTrans

NEMO_TEST_CODE = '''
module test
contains
subroutine tmp()
  integer :: i, a
  integer, dimension(:) :: b, c, d
  do i = 1, 20, 2
    a = 2 * i + d(i)
    c(i) = a
    b(i) = b(i) + a + c(i)
  enddo
end subroutine tmp
end module test'''

DOUBLE_LOOP = ("program do_loop\n"
               "use kind_params, only: wp\n"
               "integer :: ji, jj\n"
               "integer, parameter :: jpi=16, jpj=16\n"
               "real(kind=wp) :: sto_tmp(jpi, jpj)\n"
               "do jj = 1,jpj\n"
               "  do ji = 1,jpi\n"
               "    sto_tmp(ji, jj) = 1.0d0\n"
               "  end do\n"
               "end do\n"
               "end program do_loop\n")


def test_acc_data_region(fortran_reader, fortran_writer):
    ''' Test that an ACCDataDirective node generates the expected code. '''
    # Generate PSyIR from Fortran code.
    psyir = fortran_reader.psyir_from_source(NEMO_TEST_CODE)
    sched = psyir.walk(Schedule)[0]
    dtrans = ACCDataTrans()
    dtrans.apply(sched)
    result = fortran_writer(sched)
    assert ("  !$acc data copyin(d,b) create(c)\n"
            "  do i = 1, 20, 2\n" in result)
    assert ("  enddo\n"
            "  !$acc end data\n" in result)
    assigns = sched.walk(Assignment)
    # Remove the read from array 'd'
    assigns[0].detach()
    result = fortran_writer(sched)
    assert ("  !$acc data copyin(b) create(c)\n"
            "  do i = 1, 20, 2\n" in result)
    # Remove the readwrite of array 'b'
    assigns[2].detach()
    result = fortran_writer(sched)
    assert ("  !$acc data create(c)\n"
            "  do i = 1, 20, 2\n" in result)


def test_acc_data_region_contains_struct(fortran_reader, fortran_writer):
    '''
    Test that we generate correct code if a data region includes references
    to structures.
    '''
    psyir = fortran_reader.psyir_from_source('''
module test
  use some_mod, only: grid_type
  type(grid_type) :: grid
contains
subroutine tmp()
  integer :: i
  integer, dimension(:) :: b

  do i = 1, 20, 2
    b(i) = b(i) + i + grid%flag
    grid%data(i) = i
    grid%weights(i) = 1.0
  enddo
end subroutine tmp
end module test''')
    sched = psyir.walk(Schedule)[0]
    dtrans = ACCDataTrans()
    dtrans.apply(sched)
    gen = fortran_writer(sched)
    assert ("  !$acc data copyin(grid%flag,b) "
            "copyout(grid%data,grid%weights) copy(grid)\n"
            "  do i = 1, 20, 2\n"
            "    b(i) = b(i) + i + grid%flag\n"
            "    grid%data(i) = i\n"
            "    grid%weights(i) = 1.0\n"
            "  enddo\n"
            "  !$acc end data\n" in gen)


def test_acc_data_region_clause_order(fortran_reader, fortran_writer):
    '''Test that generated data clauses are emitted in the order copyin,
    copyout, copy.'''
    psyir = fortran_reader.psyir_from_source('''
module test
  real :: a(10), b(10), c(10)
contains
  subroutine tmp()
    integer :: i
    do i = 1, 10
      b(i) = a(i)
      c(i) = c(i) + 1.0
    end do
  end subroutine tmp
end module test''')
    sched = psyir.walk(Schedule)[0]
    ACCDataTrans().apply(sched)
    result = fortran_writer(sched)
    assert "  !$acc data copyin(a) copyout(b) copy(c)\n" in result


@pytest.mark.parametrize("default_present, expected",
                         [(True, " default(present)"), (False, "")])
def test_acc_kernels(default_present, expected, fortran_reader,
                     fortran_writer):
    '''
    Tests that an OpenACC kernels directive is handled correctly.
    '''
    psyir = fortran_reader.psyir_from_source(NEMO_TEST_CODE)
    schedule = psyir.children[0].children[0]

    # Now apply a kernels transform
    ktrans = ACCKernelsTrans()
    options = {"default_present": default_present}
    ktrans.apply(schedule[0], options)

    result = fortran_writer(schedule)
    correct = f'''  !$acc kernels{expected}
  do i = 1, 20, 2
    a = 2 * i + d(i)
    c(i) = a
    b(i) = b(i) + a + c(i)
  enddo
  !$acc end kernels'''
    assert correct in result


def test_acc_parallel(fortran_reader):
    '''Tests that an OpenACC parallel directive is handled correctly.
    '''
    # Generate fparser2 parse tree from Fortran code.
    psyir = fortran_reader.psyir_from_source(NEMO_TEST_CODE)
    schedule = psyir.children[0].children[0]

    # Now apply an ACC parallel transform
    dtrans = ACCDataTrans()
    ktrans = ACCParallelTrans()

    ktrans.apply(schedule[0])
    dtrans.apply(schedule[0])

    # Disable node validation to avoid having to add a data region
    fort_writer = FortranWriter(check_global_constraints=False)
    result = fort_writer(schedule)

    correct = '''!$acc parallel default(present)
  do i = 1, 20, 2
    a = 2 * i + d(i)
    c(i) = a
    b(i) = b(i) + a + c(i)
  enddo
  !$acc end parallel'''
    assert correct in result


def test_acc_loop(fortran_reader, fortran_writer):
    ''' Tests that an OpenACC loop directive is handled correctly. '''
    psyir = fortran_reader.psyir_from_source(DOUBLE_LOOP)
    schedule = psyir.children[0]
    acc_trans = ACCLoopTrans()
    # An ACC Loop must be within a KERNELS or PARALLEL region
    kernels_trans = ACCKernelsTrans()
    kernels_trans.apply(schedule.children)
    loops = schedule[0].walk(Loop)
    acc_trans.apply(loops[0], {"sequential": True})
    result = fortran_writer(schedule)
    assert ("  !$acc kernels\n"
            "  !$acc loop seq\n"
            "  do jj = 1, jpj, 1\n" in result)
    loop_dir = loops[0].ancestor(Directive)
    # Rather than keep apply the transformation with different options,
    # change the internal state of the Directive directly.
    loop_dir._sequential = False
    result = fortran_writer(schedule)
    assert ("  !$acc kernels\n"
            "  !$acc loop independent\n"
            "  do jj = 1, jpj, 1\n" in result)
    loop_dir._collapse = 2
    result = fortran_writer(schedule)
    assert ("  !$acc kernels\n"
            "  !$acc loop independent collapse(2)\n"
            "  do jj = 1, jpj, 1\n" in result)
    loop_dir._independent = False
    result = fortran_writer(schedule)
    assert ("  !$acc kernels\n"
            "  !$acc loop collapse(2)\n"
            "  do jj = 1, jpj, 1\n" in result)
    loop_dir._collapse = None
    result = fortran_writer(schedule)
    assert ("  !$acc kernels\n"
            "  !$acc loop\n"
            "  do jj = 1, jpj, 1\n" in result)
    loop_dir._gang = True
    result = fortran_writer(schedule)
    assert ("  !$acc kernels\n"
            "  !$acc loop gang\n"
            "  do jj = 1, jpj, 1\n" in result)
    loop_dir._vector = True
    result = fortran_writer(schedule)
    assert ("  !$acc kernels\n"
            "  !$acc loop gang vector\n"
            "  do jj = 1, jpj, 1\n" in result)

    # Check clause inconsistencies are caught when using the apply method
    for clause in ("gang", "vector"):
        with pytest.raises(ValueError) as err:
            acc_trans.apply(loops[0], {"sequential": True, clause: True})
        assert ("The OpenACC seq clause cannot be used in conjunction with the"
                " gang or vector clauses." in str(err.value))


def test_gocean_acc_parallel():
    '''Test that an ACC PARALLEL directive in a 'classical' API (gocean here)
    is created correctly.

    '''
    _, invoke = get_invoke("single_invoke.f90", "gocean",
                           idx=0, dist_mem=False)

    ptrans = ACCParallelTrans()
    ptrans.apply(invoke.schedule[0])

    # omp_sched is a GOInvokeSchedule, which is not yet supported.
    # So only convert starting from the OMPParallelDirective. Also, disable
    # node validation so as to avoid the need for a data region.
    fvisitor = FortranWriter(check_global_constraints=False)
    result = fvisitor(invoke.schedule[0])
    assert "!$acc parallel default(present)\ndo j =" in result
    assert "enddo\n!$acc end parallel" in result
