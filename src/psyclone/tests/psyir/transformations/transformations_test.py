# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2018-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''
API-agnostic tests for various transformation classes.
'''

import sys
import os
import pytest
from fparser.common.readfortran import FortranStringReader
from psyclone.psyir.nodes import (
    CodeBlock, Literal, Loop, Node, Reference, Schedule, Statement,
    ACCLoopDirective, OMPMasterDirective, Fparser2CodeBlock,
    OMPDoDirective, OMPLoopDirective, Routine)
from psyclone.psyir.symbols import (
     ContainerSymbol, ScalarType, ImportInterface, DataSymbol)
from psyclone.psyir.transformations import (
    ProfileTrans, RegionTrans, TransformationError, OMPTaskloopTrans,
    OMPDeclareTargetTrans, ACCLoopTrans, OMPParallelTrans)
from psyclone.tests.utilities import get_invoke
from psyclone.transformations import (
    ACCEnterDataTrans, ACCParallelTrans, OMPLoopTrans,
    OMPSingleTrans, OMPMasterTrans)
from psyclone.parse.algorithm import parse
from psyclone.psyGen import PSyFactory

GOCEAN_BASE_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                                os.pardir, os.pardir, "test_files",
                                "gocean1p0")


@pytest.fixture(name="sample_psyir")
def sample_psyir_fixture(fortran_reader):
    ''' Snippet of code converted to PSyIR to use during the tests. '''
    code = '''
    subroutine my_subroutine()
        integer, dimension(10, 10) :: A
        integer :: i
        integer :: j
        do i = 1, 10
            do j = 1, 10
                A(i, j) = 0
            end do
        end do
        do i = 1, 10
            do j = 1, 10
                A(i, j) = 0
            end do
        end do
    end subroutine
    '''
    return fortran_reader.psyir_from_source(code)


def test_accloop():
    ''' Generic tests for the ACCLoopTrans transformation class '''
    trans = ACCLoopTrans()
    assert trans.name == "ACCLoopTrans"
    assert str(trans) == "Adds an 'OpenACC loop' directive to a loop"

    cnode = Statement()
    tdir = trans._directive([cnode])
    assert isinstance(tdir, ACCLoopDirective)


def test_accparallel():
    ''' Generic tests for the ACCParallelTrans class '''
    acct = ACCParallelTrans()
    assert acct.name == "ACCParallelTrans"
    assert acct._default_present is True

    acct = ACCParallelTrans(default_present=False)
    assert acct.name == "ACCParallelTrans"
    assert acct._default_present is False

    with pytest.raises(TypeError) as err:
        _ = ACCParallelTrans(default_present=3)
    assert ("The provided 'default_present' argument must be a boolean, "
            "but found '3'." in str(err.value))


def test_accparalleltrans_validate(fortran_reader):
    ''' Test that ACCParallelTrans validation fails if it contains non-allowed
    constructs. '''

    accparalleltrans = ACCParallelTrans()

    code = '''
    function myfunc(a)
        integer :: a
        integer :: myfunc
    end function
    subroutine my_subroutine()
        integer, dimension(10, 10) :: A
        integer :: i
        integer :: j
        character*8 :: ca, cb
        character :: cc(8), cd(8)
        character :: command
        do i = 1, 10
            do j = 1, 10
                A(i, j) = myfunc(3)
            end do
        end do
        do i = 1, 10
            do j = 1, 10
                char = 'a' // 'b'
            end do
        end do
        do i = 1, 10
            do j = 1, 10
                A(i, j) = ADJUSTR(command)
            end do
        end do
        do i = 1, 8
            ca(i) = cb(i)
        end do
        do i = 1, 8
            cc(i) = cd(i)
        end do
    end subroutine
    '''
    psyir = fortran_reader.psyir_from_source(code)
    loops = psyir.walk(Loop, stop_type=Loop)

    with pytest.raises(TransformationError) as err:
        accparalleltrans.validate(loops[0])
    assert ("'myfunc' is not available on the accelerator device, and "
            "therefore it cannot be called from within an ACC parallel region."
            in str(err.value))

    with pytest.raises(TransformationError) as err:
        accparalleltrans.validate(loops[1])
    assert ("Nodes of type 'Fparser2CodeBlock' cannot be enclosed by a "
            "ACCParallelTrans transformation" in str(err.value))

    with pytest.raises(TransformationError) as err:
        accparalleltrans.validate(loops[2], options={'allow_strings': True})
    assert ("'ADJUSTR' is not available on the default accelerator "
            "device. Use the 'device_string' option to specify a different "
            "device." in str(err.value))

    with pytest.raises(TransformationError) as err:
        accparalleltrans.validate(loops[2], options={
            'device_string': 'nvfortran-all',
            'allow_strings': True
        })
    assert ("'ADJUSTR' is not available on the 'nvfortran-all' accelerator"
            " device. Use the 'device_string' option to specify a different "
            "device." in str(err.value))

    # Character substrings and no verbose option
    with pytest.raises(TransformationError) as err:
        accparalleltrans.validate(loops[3])
    assert ("ACCParallelTrans doesn't enclose regions that use characters, "
            "but found: 'ca(i)', use the 'allow_strings' transformation option"
            " to offload this region." in str(err.value))
    assert loops[3].preceding_comment == ""

    # Character array and verbose option
    with pytest.raises(TransformationError) as err:
        accparalleltrans.validate(loops[4], options={'verbose': True})
    assert ("ACCParallelTrans doesn't enclose regions that use characters, "
            "but found: 'cc(i)', use the 'allow_strings' transformation option"
            " to offload this region." in str(err.value))
    assert ("but found: 'cc(i)', use the 'allow_strings'"
            in loops[4].preceding_comment)

    # These validate with the right option
    accparalleltrans.validate(loops[3], options={'allow_strings': True})
    accparalleltrans.validate(loops[4], options={'allow_strings': True})


def test_accenterdata():
    ''' Generic tests for the ACCEnterDataTrans class '''
    acct = ACCEnterDataTrans()
    assert acct.name == "ACCEnterDataTrans"
    assert str(acct) == "Adds an OpenACC 'enter data' directive"


def test_accenterdata_check_child_async_mismatch(fortran_reader):
    '''Check that check_child_async() rejects children with a different
    async queue value.

    '''
    code = '''
    subroutine my_subroutine()
        integer, dimension(10) :: a
        integer :: i
        do i = 1, 10
            a(i) = i
        end do
    end subroutine
    '''
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    parallel_trans = ACCParallelTrans()
    parallel_trans.apply(routine.walk(Loop)[0], options={"async_queue": 1})

    enter_trans = ACCEnterDataTrans()
    with pytest.raises(TransformationError) as err:
        enter_trans.check_child_async(routine, 2)
    assert ("Try to make an ACCEnterDataTrans with async_queue different "
            "than the one in child kernels" in str(err.value))


def test_ompdeclaretargettrans_detached_scope_fallback(sample_psyir,
                                                       monkeypatch):
    '''Exercise the fallback path used when an access node has no scope.

    '''
    ompdeclaretargettrans = OMPDeclareTargetTrans()
    routine = sample_psyir.walk(Routine)[0]
    ref1 = sample_psyir.walk(Reference)[2]
    ref1.symbol.interface = ImportInterface(ContainerSymbol('my_mod'))

    class DummySig:  # pylint: disable=too-few-public-methods
        '''Minimal signature object with a variable name.'''
        var_name = "a"

    class DummyAccess:  # pylint: disable=too-few-public-methods
        '''Minimal access-info object that stores a node.'''
        def __init__(self, node):
            self.node = node

    class DummyVAM:  # pylint: disable=too-few-public-methods
        '''Minimal variable-access map replacement for this test.'''
        all_signatures = [DummySig()]

        def __getitem__(self, _):
            return [DummyAccess(Statement())]

    monkeypatch.setattr(routine, "reference_accesses", lambda: DummyVAM())
    with pytest.raises(TransformationError) as err:
        ompdeclaretargettrans.apply(routine)
    assert "accesses the imported symbol" in str(err.value)


def test_omptaskloop_no_collapse():
    ''' Check that the OMPTaskloopTrans.directive() method rejects
    the collapse argument '''
    trans = OMPTaskloopTrans()
    cnode = Node()
    with pytest.raises(NotImplementedError) as err:
        trans._directive(cnode, collapse=True)
    assert ("The COLLAPSE clause is not yet supported for "
            "'!$omp taskloop' directives" in str(err.value))


def test_omptaskloop_getters_and_setters():
    ''' Check that the OMPTaskloopTrans getters and setters
    correctly throw TransformationErrors on illegal values '''
    trans = OMPTaskloopTrans()
    assert "Adds an 'OpenMP TASKLOOP' directive to a loop" in str(trans)
    with pytest.raises(TransformationError) as err:
        trans.omp_num_tasks = "String"
    assert "num_tasks must be an integer or None, got str" in str(err.value)
    with pytest.raises(TransformationError) as err:
        trans.omp_num_tasks = -1
    assert "num_tasks must be a positive integer, got -1" in str(err.value)
    with pytest.raises(TransformationError) as err:
        trans.omp_grainsize = "String"
    assert "grainsize must be an integer or None, got str" in str(err.value)
    with pytest.raises(TransformationError) as err:
        trans.omp_grainsize = -1
    assert "grainsize must be a positive integer, got -1" in str(err.value)
    trans.omp_num_tasks = 32
    assert trans.omp_num_tasks == 32
    with pytest.raises(TransformationError) as err:
        trans.omp_grainsize = 32
    assert ("The grainsize and num_tasks clauses would both "
            "be specified for this Taskloop transformation"
            in str(err.value))
    trans.omp_num_tasks = None
    assert trans.omp_num_tasks is None
    trans.omp_grainsize = 32
    assert trans.omp_grainsize == 32
    trans.grainsize = None
    assert trans.grainsize is None

    trans = OMPTaskloopTrans(num_tasks=32)
    assert trans.omp_num_tasks == 32
    trans = OMPTaskloopTrans(grainsize=32)
    assert trans.omp_grainsize == 32

    with pytest.raises(TransformationError) as err:
        trans = OMPTaskloopTrans(grainsize=32, num_tasks=32)
    assert ("The grainsize and num_tasks clauses would both "
            "be specified for this Taskloop transformation"
            in str(err.value))

    with pytest.raises(TypeError) as err:
        trans = OMPTaskloopTrans(nogroup=32)
    assert "Expected nogroup to be a bool but got a int" in str(err.value)


def test_omptaskloop_apply(monkeypatch):
    '''Check that the lowering method in the OMPTaskloopDirective
    class generates the expected code when passing options to
    the OMPTaskloopTrans's apply method and correctly overrides the
    taskloop's inbuilt value. Use the gocean API.
    '''
    _, invoke_info = parse(os.path.join(GOCEAN_BASE_PATH, "single_invoke.f90"),
                           api="gocean")
    taskloop = OMPTaskloopTrans()
    master = OMPMasterTrans()
    parallel = OMPParallelTrans()
    psy = PSyFactory("gocean", distributed_memory=False).\
        create(invoke_info)
    schedule = psy.invokes.invoke_list[0].schedule

    # Check that the _nogroup clause isn't changed during apply
    assert taskloop._nogroup is False
    taskloop.apply(schedule.children[0], {"nogroup": True})
    assert taskloop._nogroup is False
    taskloop_node = schedule.children[0]
    master.apply(schedule.children[0])
    parallel.apply(schedule.children[0])

    code = str(psy.gen)

    clauses = " nogroup"
    assert (
        f"  !$omp parallel default(shared) private(i,j)\n"
        f"    !$omp master\n"
        f"    !$omp taskloop{clauses}\n"
        f"    do" in code)
    assert (
        "    enddo\n"
        "    !$omp end taskloop\n"
        "    !$omp end master\n"
        "    !$omp end parallel" in code)

    assert taskloop_node.begin_string() == "omp taskloop"

    # Create a fake validate function to throw an exception
    def validate(self, options, **kwargs):
        raise TransformationError("Fake error")
    monkeypatch.setattr(taskloop, "validate", validate)
    # Test that the nogroup attribute isn't permanently changed if validate
    # throws an exception
    assert taskloop._nogroup is False
    with pytest.raises(TransformationError) as excinfo:
        _, invoke_info = parse(os.path.join(GOCEAN_BASE_PATH,
                               "single_invoke.f90"), api="gocean")
        schedule = psy.invokes.invoke_list[0].schedule
        taskloop.apply(schedule[0], {"nogroup": True})
    assert "Fake error" in str(excinfo.value)
    assert taskloop._nogroup is False


def test_ompdeclaretargettrans(sample_psyir, fortran_writer):
    ''' Test OMPDeclareTargetTrans works as expected.'''

    # Try to insert a OMPDeclareTarget on a wrong node type
    ompdeclaretargettrans = OMPDeclareTargetTrans()
    loop = sample_psyir.walk(Loop)[0]
    with pytest.raises(TransformationError) as err:
        ompdeclaretargettrans.apply(loop)
    assert ("The OMPDeclareTargetTrans must be applied to a sub-class of Kern "
            "or Routine but got 'Loop'." in str(err.value))

    # Insert a OMPDeclareTarget on a Routine
    routine = sample_psyir.walk(Routine)[0]
    ompdeclaretargettrans.apply(routine)
    expected = '''\
subroutine my_subroutine()
  integer :: i
  integer :: j
  integer, dimension(10,10) :: a

  !$omp declare target
  do i = 1, 10, 1
'''
    assert expected in fortran_writer(sample_psyir)

    # If the OMPDeclareTarget directive is already there do not repeat it
    previous_num_children = len(routine.children)
    ompdeclaretargettrans.apply(routine)
    assert previous_num_children == len(routine.children)


def test_ompdeclaretargettrans_with_globals(sample_psyir, parser):
    ''' Test that the ompdelcaretarget is not added if there is any global
    symbol'''
    ompdeclaretargettrans = OMPDeclareTargetTrans()
    routine = sample_psyir.walk(Routine)[0]
    ref1 = sample_psyir.walk(Reference)[2]

    # Symbols that come from an import can not be in the GPU
    ref1.symbol.interface = ImportInterface(ContainerSymbol('my_mod'))
    with pytest.raises(TransformationError) as err:
        ompdeclaretargettrans.apply(routine)
    assert ("routine 'my_subroutine' accesses the imported symbol "
            "'a: DataSymbol<Array<Scalar<INTEGER, UNDEFINED>, shape=[10, 10]>,"
            " Import(container='my_mod')>'. If this symbol "
            "represents data then it must first be converted to a routine "
            "argument using the KernelImportsToArguments transformation."
            in str(err.value))

    # If the symbol is inside a CodeBlock it is also captured
    reader = FortranStringReader('''
    subroutine mytest
        not_declared1 = not_declared1 + not_declared2
    end subroutine mytest''')
    prog = parser(reader)
    block = Fparser2CodeBlock(
        prog.children[0].children[1].children[0].children,
        CodeBlock.Structure.EXPRESSION)
    ref1.replace_with(block)
    with pytest.raises(TransformationError) as err:
        ompdeclaretargettrans.apply(routine)
    assert ("routine 'my_subroutine' accesses the imported symbol "
            "'a: DataSymbol<Array<Scalar<INTEGER, UNDEFINED>, shape=[10, 10]>,"
            " Import(container='my_mod')>'. If this symbol "
            "represents data then it must first be converted to a routine "
            "argument using the KernelImportsToArguments transformation."
            in str(err.value))


def test_omplooptrans_properties():
    ''' Test that the OMPLoopTrans properties assign and return the expected
    values and raise errors when necessary. '''

    # Check default values
    omplooptrans = OMPLoopTrans()
    assert omplooptrans.omp_schedule == "auto"
    assert omplooptrans.omp_directive == "do"

    # Use setters with valid values
    omplooptrans.omp_schedule = "dynamic,2"
    omplooptrans.omp_directive = "paralleldo"
    assert omplooptrans.omp_schedule == "dynamic,2"
    assert omplooptrans.omp_directive == "paralleldo"

    # Setting things at the constructor also works
    omplooptrans = OMPLoopTrans(omp_schedule="dynamic,2",
                                omp_directive="loop")
    assert omplooptrans.omp_schedule == "dynamic,2"
    assert omplooptrans.omp_directive == "loop"

    # Use setters with invalid values
    with pytest.raises(TypeError) as err:
        omplooptrans.omp_directive = "invalid"
    assert ("The OMPLoopTrans.omp_directive property must be a str with "
            "the value of ['do', 'paralleldo', 'teamsdistributeparalleldo', "
            "'teamsloop', 'loop'] but found a 'str' with value 'invalid'."
            in str(err.value))

    with pytest.raises(TypeError) as err:
        omplooptrans.omp_schedule = 3
    assert ("The OMPLoopTrans.omp_schedule property must be a 'str' but"
            " found a 'int'." in str(err.value))

    with pytest.raises(ValueError) as err:
        omplooptrans.omp_schedule = "invalid"
    assert ("Valid OpenMP schedules are ['runtime', 'static', 'dynamic', "
            "'guided', 'auto', 'none'] but got 'invalid'." in str(err.value))

    with pytest.raises(ValueError) as err:
        omplooptrans.omp_schedule = "auto,3"
    assert ("Cannot specify a chunk size when using an OpenMP schedule "
            "of 'auto'." in str(err.value))

    with pytest.raises(ValueError) as err:
        omplooptrans.omp_schedule = "dynamic,a"
    assert ("Supplied OpenMP schedule 'dynamic,a' has an invalid chunk-size."
            in str(err.value))

    with pytest.raises(ValueError) as err:
        omplooptrans.omp_schedule = "dynamic,"
    assert ("Supplied OpenMP schedule 'dynamic,' has an invalid chunk-size."
            in str(err.value))


def test_omplooptrans_apply(sample_psyir, fortran_writer):
    ''' Test OMPLoopTrans works as expected with the different options. '''

    # By default it adds a OMPDoDirective with static schedule
    omplooptrans = OMPLoopTrans()
    tree = sample_psyir.copy()
    omplooptrans.apply(tree.walk(Loop)[0])
    assert isinstance(tree.walk(Loop)[0].parent, Schedule)
    assert isinstance(tree.walk(Loop)[0].parent.parent, OMPDoDirective)
    assert tree.walk(Loop)[0].parent.parent._omp_schedule == 'auto'

    # The omp_schedule can be changed
    omplooptrans = OMPLoopTrans(omp_schedule="dynamic,2")
    ompparalleltrans = OMPParallelTrans()
    tree = sample_psyir.copy()
    loop1 = tree.walk(Loop)[0]
    omplooptrans.apply(loop1)
    assert isinstance(loop1.parent, Schedule)
    assert isinstance(loop1.parent.parent, OMPDoDirective)
    assert loop1.parent.parent._omp_schedule == 'dynamic,2'
    ompparalleltrans.apply(loop1.parent.parent)  # Needed for generation

    # The omp_directive can be changed
    omplooptrans = OMPLoopTrans(omp_directive="loop")
    loop2 = tree.walk(Loop, stop_type=Loop)[1]
    omplooptrans.apply(loop2, {'collapse': 2})
    assert isinstance(loop2.parent, Schedule)
    assert isinstance(loop2.parent.parent, OMPLoopDirective)
    ompparalleltrans.apply(loop2.parent.parent)  # Needed for generation

    # Check that the full resulting code looks like this
    expected = '''
  !$omp parallel default(shared) private(i,j)
  !$omp do schedule(dynamic,2)
  do i = 1, 10, 1
    do j = 1, 10, 1
      a(i,j) = 0
    enddo
  enddo
  !$omp end do
  !$omp end parallel
  !$omp parallel default(shared) private(i,j)
  !$omp loop collapse(2)
  do i = 1, 10, 1
    do j = 1, 10, 1
      a(i,j) = 0
    enddo
  enddo
  !$omp end loop
  !$omp end parallel\n'''

    assert expected in fortran_writer(tree)


def test_omploop_trans_new_options(sample_psyir):
    ''' Test the new options and validation methods work correctly using
    OMPLoopTrans apply'''
    omplooptrans = OMPLoopTrans()
    tree = sample_psyir.copy()

    # Check we get the relevant error message when adding multiple invalid
    # options.
    with pytest.raises(ValueError) as excinfo:
        omplooptrans.apply(tree.walk(Loop)[0], fakeoption1=1, fakeoption2=2)
    assert ("'OMPLoopTrans' received invalid options ['fakeoption1', "
            "'fakeoption2']. Valid options are ['node_type_check', "
            "'verbose', 'collapse', 'force', 'ignore_dependencies_for', "
            "'privatise_arrays', 'sequential', 'nowait', 'reduction_ops', "
            "'force_private', 'options', 'reprod', 'enable_reductions']."
            == str(excinfo.value))

    # Check we get the relevant error message when submitting multiple
    # options with the wrong type
    with pytest.raises(TypeError) as excinfo:
        omplooptrans.apply(tree.walk(Loop)[0], verbose=3, force="a")
    assert ("'OMPLoopTrans' received options with the wrong types:\n"
            "'verbose' option expects type 'bool' but received '3' "
            "of type 'int'.\n"
            "'force' option expects type 'bool' but received 'a' "
            "of type 'str'.\n"
            "Please see the documentation and check the provided types."
            == str(excinfo.value))

    with pytest.raises(TypeError) as excinfo:
        omplooptrans.apply(tree.walk(Loop)[0], collapse="x")
    if sys.version_info >= (3, 10):
        assert ("'OMPLoopTrans' received options with the wrong types:\n"
                "'collapse' option expects type" in str(excinfo.value))
        assert ("received 'x' of type 'str'.\nPlease see the documentation "
                "and check the provided types." in str(excinfo.value))
    else:
        assert ("The 'collapse' argument must be an integer or a bool but "
                "got an object of type" in str(excinfo.value))


def test_omplooptrans_apply_nowait(fortran_reader, fortran_writer):
    '''Test the behaviour of the OMPLoopTrans is as expected when
    we request nowait.'''
    code = """
    subroutine x()
        integer :: i
        integer, dimension(100) :: arr
        do i = 1, 100
            arr(i) = i
        end do
        do i = 1, 100
            arr(i) = i
        end do
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    otrans = OMPParallelTrans()
    looptrans = OMPLoopTrans(omp_directive="do")
    routine = psyir.walk(Routine)[0]
    loops = psyir.walk(Loop)
    otrans.apply(routine.children[:])
    looptrans.apply(loops[0], options={"nowait": True})
    looptrans.apply(loops[1], options={"nowait": True})
    out = fortran_writer(psyir)
    correct = """subroutine x()
  integer :: i
  integer, dimension(100) :: arr

  !$omp parallel default(shared) private(i)
  !$omp do schedule(auto)
  do i = 1, 100, 1
    arr(i) = i
  enddo
  !$omp end do nowait
  !$omp barrier
  !$omp do schedule(auto)
  do i = 1, 100, 1
    arr(i) = i
  enddo
  !$omp end do nowait
  !$omp barrier
  !$omp end parallel

end subroutine x"""
    assert correct in out

    code = """
    subroutine x()
        integer :: i, j
        integer, dimension(100) :: arr, arr2
        do i = 1, 100
           j = i + i
            arr(i) = j
        end do
        do i = 1, 100
            j = i + i
            arr2(i) = j
        end do
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    otrans = OMPParallelTrans()
    looptrans = OMPLoopTrans(omp_directive="do")
    routine = psyir.walk(Routine)[0]
    loops = psyir.walk(Loop)
    otrans.apply(routine.children[:])
    looptrans.apply(loops[0], options={"nowait": True})
    looptrans.apply(loops[1], options={"nowait": True})
    out = fortran_writer(psyir)
    correct = """subroutine x()
  integer :: i
  integer :: j
  integer, dimension(100) :: arr
  integer, dimension(100) :: arr2

  !$omp parallel default(shared) private(i,j)
  !$omp do schedule(auto)
  do i = 1, 100, 1
    j = i + i
    arr(i) = j
  enddo
  !$omp end do nowait
  !$omp do schedule(auto)
  do i = 1, 100, 1
    j = i + i
    arr2(i) = j
  enddo
  !$omp end do nowait
  !$omp barrier
  !$omp end parallel

end subroutine x"""
    assert correct in out

    # Check nowait is ignored on OMPParallelDo
    code = """
    subroutine x()
        integer :: i
        integer, dimension(100) :: arr
        do i = 1, 100
            arr(i) = i
        end do
        do i = 1, 100
            arr(i) = i
        end do
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    looptrans = OMPLoopTrans(omp_directive="paralleldo")
    routine = psyir.walk(Routine)[0]
    loops = psyir.walk(Loop)
    looptrans.apply(loops[0], options={"nowait": True})
    looptrans.apply(loops[1], options={"nowait": True})
    out = fortran_writer(psyir)
    assert "nowait" not in out

    # Check nowait is ignored when loop is its own dependency
    code = """
    subroutine x()
        integer :: i, j
        integer, dimension(100) :: arr
        do j = 1, 5
        do i = 1, 100
            arr(i) = i
        end do
        end do
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    otrans = OMPParallelTrans()
    looptrans = OMPLoopTrans(omp_directive="do")
    routine = psyir.walk(Routine)[0]
    loops = psyir.walk(Loop)
    otrans.apply(loops[1])
    looptrans.apply(loops[1], options={"nowait": True})
    out = fortran_writer(psyir)
    assert "nowait" not in out

    # Check nowait is added when there is no other dependency and all the
    # ancestor Loops are iteration independent.
    code = """
    subroutine x()
        integer :: i, j, k
        integer, dimension(100, 100, 100) :: arr
        do i = 1, 100
          do j = 1, 100
            do k = 1, 100
              arr(i, j, k) = i + j + k
            end do
          end do
        end do
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    otrans = OMPParallelTrans()
    looptrans = OMPLoopTrans(omp_directive="do")
    routine = psyir.walk(Routine)[0]
    loops = psyir.walk(Loop)
    otrans.apply(loops[0])
    looptrans.apply(loops[2], nowait=True)
    out = fortran_writer(psyir)
    assert "nowait" in out

    # Check nowait is not added when one of the ancestor Loops cause a
    # dependency (regardless of middle loops that are iteration
    # indepenedent).
    # TODO #3624: Inserting the correct barriers in the middle of the
    # loop nest could make the nowait possible here.
    code = """
    subroutine x()
        integer :: i, j, k
        integer, dimension(100, 100) :: arr
        do i = 1, 50
          do j = 1, 100
            do k = 1, 50
              arr(i + k, j) = i + j + k
            end do
          end do
        end do
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    otrans = OMPParallelTrans()
    looptrans = OMPLoopTrans(omp_directive="do")
    routine = psyir.walk(Routine)[0]
    loops = psyir.walk(Loop)
    otrans.apply(loops[0])
    looptrans.apply(loops[2], nowait=True)
    out = fortran_writer(psyir)
    assert "nowait" not in out

    # Check nowait is added for the case seen in the real use cases
    code = """subroutine x()
    integer, parameter :: r_um = 8
    real, dimension(:,:,:) :: um_array
    real, dimension(:) :: lfric_array
    integer, dimension(:,:) :: map
    integer :: i, k, nlayers, seg_len

    do k = 1, nlayers
      do i = 1, seg_len
        um_array(i, 1, k) = real(lfric_array(map(1, i) + k), r_um)
      end do
    end do
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    otrans = OMPParallelTrans()
    looptrans = OMPLoopTrans(omp_directive="do")
    routine = psyir.walk(Routine)[0]
    loops = psyir.walk(Loop)
    otrans.apply(loops[0])
    looptrans.apply(loops[1], nowait=True)
    out = fortran_writer(psyir)
    correct = """  !$omp parallel default(shared) private(i,k)
  do k = 1, nlayers, 1
    !$omp do schedule(auto)
    do i = 1, seg_len, 1
      um_array(i,1,k) = REAL(lfric_array(map(1,i) + k), kind=r_um)
    enddo
    !$omp end do nowait
  enddo
  !$omp barrier
  !$omp end parallel"""
    assert correct in out


@pytest.mark.parametrize("omp_directive", ["do", "loop", "paralleldo"])
def test_omplooptrans_nested_loop_directives_error(
        fortran_reader, omp_directive):
    '''Test that OMPLoopTrans raises a TransformationError if the target loop
    already contains or is contained within an OpenMP loop directive.'''
    code = """
    subroutine test()
        integer :: i, k
        integer, dimension(100, 100) :: arr
        do k = 1, 100
            do i = 1, 100
                arr(i, k) = 1
            end do
        end do
    end subroutine test"""
    ltrans = OMPLoopTrans(omp_directive=omp_directive)

    # Outer loop transformed first, then inner loop.
    psyir = fortran_reader.psyir_from_source(code)
    outer_loop, inner_loop = psyir.walk(Loop)
    ltrans.apply(outer_loop)
    with pytest.raises(
        TransformationError,
        match=("Cannot apply OMPLoopTrans to a loop that is already within an "
               "OpenMP loop directive."),
    ):
        ltrans.apply(inner_loop)

    # Inner loop transformed first, then outer loop.
    psyir = fortran_reader.psyir_from_source(code)
    outer_loop, inner_loop = psyir.walk(Loop)
    ltrans.apply(inner_loop)
    with pytest.raises(
        TransformationError,
        match=(r"Nodes of type 'OMP.*Directive' cannot be enclosed by a "
               r"OMPLoopTrans transformation"),
    ):
        ltrans.apply(outer_loop)


def test_regiontrans_wrong_children():
    ''' Check that the validate method raises the expected error if
        passed the wrong children of a Node. (e.g. those representing the
        bounds of a Loop.) '''
    # RegionTrans is abstract so use a concrete sub-class
    rtrans = ACCParallelTrans()
    # Construct a valid Loop in the PSyIR
    parent = Loop(DataSymbol("ji", ScalarType.integer_type()))
    parent.addchild(Literal("1", ScalarType.integer_type()))
    parent.addchild(Literal("10", ScalarType.integer_type()))
    parent.addchild(Literal("1", ScalarType.integer_type()))
    parent.addchild(Schedule())
    with pytest.raises(TransformationError) as err:
        RegionTrans.validate(rtrans, parent.children)
    assert ("Cannot apply a transformation to multiple nodes when one or more "
            "is a Schedule" in str(err.value))


# Tests for OMPSingleTrans
def test_ompsingle():
    ''' Generic tests for the OMPSingleTrans transformation class '''
    trans = OMPSingleTrans()
    assert trans.name == "OMPSingleTrans"
    assert str(trans) == "Insert an OpenMP Single region"

    assert trans.omp_nowait is False
    trans.omp_nowait = True
    assert trans.omp_nowait is True


def test_ompsingle_invalid_nowait():
    ''' Tests to check OMPSingle rejects invalid attempts
        to pass nowait argument '''
    trans = OMPSingleTrans()
    with pytest.raises(TypeError) as err:
        trans.omp_nowait = "string"
    assert ("Expected nowait to be a bool but got a str"
            in str(err.value))


def test_ompsingle_nested():
    ''' Tests to check OMPSingle rejects being applied to another OMPSingle '''
    _, invoke_info = parse(os.path.join(GOCEAN_BASE_PATH, "single_invoke.f90"),
                           api="gocean")
    single = OMPSingleTrans()
    psy = PSyFactory("gocean", distributed_memory=False).\
        create(invoke_info)
    schedule = psy.invokes.invoke_list[0].schedule

    single.apply(schedule[0])
    with pytest.raises(TransformationError) as err:
        single.apply(schedule[0])
    assert ("Nodes of type 'OMPSingleDirective' cannot be enclosed by a "
            "OMPSingleTrans transformation" in str(err.value))


# Tests for OMPMasterTrans
def test_ompmaster():
    ''' Generic tests for the OMPMasterTrans transformation class '''
    trans = OMPMasterTrans()
    assert trans.name == "OMPMasterTrans"
    assert str(trans) == "Insert an OpenMP Master region"


def test_ompmaster_nested():
    '''Tests to check OMPMasterTrans rejects being applied to another
    OMPMasterTrans'''

    _, invoke_info = parse(os.path.join(GOCEAN_BASE_PATH, "single_invoke.f90"),
                           api="gocean")
    master = OMPMasterTrans()
    psy = PSyFactory("gocean", distributed_memory=False).\
        create(invoke_info)
    schedule = psy.invokes.invoke_list[0].schedule

    # Successful transformation test
    node = schedule[0]
    master.apply(node)
    assert isinstance(schedule[0], OMPMasterDirective)
    assert schedule[0].dir_body[0] is node
    with pytest.raises(TransformationError) as err:
        master.apply(schedule[0])
    assert ("Nodes of type 'OMPMasterDirective' cannot be enclosed by a "
            "OMPMasterTrans transformation" in str(err.value))


# Tests for ProfileTrans


@pytest.mark.parametrize("options", [None, {"invalid": "invalid"},
                                     {"region_name": ("mod", "reg")}])
def test_profile_trans_name(options):
    '''Check that providing no option or an option not associated with the
    profile transformation does not result in anything being passed
    into ProfileNode via the name argument and that providing an
    option associated with the profile transformation does result in
    the relevant names being passed into ProfileNode via the name
    argument. This is checked by looking at the variables
    '_module_name' and '_region_name' which are set to the name
    argument values if they are provided, otherwise the variables are
    set to None.

    '''
    _, invoke = get_invoke("1_single_invoke.f90", "lfric", idx=0)
    schedule = invoke.schedule
    profile_trans = ProfileTrans()
    # TODO #2668: Deprecate options dictionary
    if options:
        profile_trans.apply(schedule.children, options=options)
    else:
        profile_trans.apply(schedule.children)
    profile_node = schedule[0]
    if options and "region_name" in options:
        assert profile_node._module_name == "mod"
        assert profile_node._region_name == "reg"
    else:
        assert profile_node._module_name is None
        assert profile_node._region_name is None


@pytest.mark.parametrize("value", [None, ["a", "b"], (), ("a",),
                                   ("a", "b", "c"), ("a", []), ([], "a")])
def test_profile_trans_invalid_name(value):
    '''Invalid name supplied to options argument.'''
    profile_trans = ProfileTrans()

    # We need to have a schedule as parent, otherwise the node
    # (with no parent) will not be allowed.
    sched = Schedule()
    node = Statement(parent=sched)
    sched.addchild(node)
    with pytest.raises(TransformationError) as excinfo:
        profile_trans.apply(node, options={"region_name": value})
    assert ("User-supplied region name must be a tuple containing "
            "two non-empty strings." in str(excinfo.value))
