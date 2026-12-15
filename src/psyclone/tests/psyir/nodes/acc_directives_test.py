# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Performs py.test tests on the OpenACC PSyIR Directive nodes. '''

import os
import textwrap

import pytest

from psyclone.core import AccessType, Signature, VariablesAccessMap
from psyclone.errors import GenerationError
from psyclone.parse.algorithm import parse
from psyclone.psyGen import PSyFactory
from psyclone.psyir.nodes import (
    ACCAsyncQueueClause,
    ACCAtomicDirective,
    ACCCopyInClause,
    ACCCopyOutClause,
    ACCCreateClause,
    ACCDataDirective,
    ACCDirective,
    ACCEnterDataDirective,
    ACCKernelsDirective,
    ACCLoopDirective,
    ACCParallelDirective,
    ACCRegionDirective,
    ACCRoutineDirective,
    ACCUpdateDirective,
    ACCWaitDirective,
    Assignment,
    BinaryOperation,
    Literal,
    Reference,
    Return,
    Routine,
    Schedule,
)
from psyclone.psyir.nodes.acc_directives import ACCAsyncMixin
from psyclone.psyir.nodes.loop import Loop
from psyclone.psyir.symbols import DataSymbol, ScalarType, Symbol, SymbolTable
from psyclone.psyir.transformations import ACCKernelsTrans, ACCLoopTrans
from psyclone.tests.utilities import Compile
from psyclone.transformations import (
    ACCDataTrans,
    ACCEnterDataTrans,
    ACCParallelTrans,
    ACCRoutineTrans,
)

BASE_PATH = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
    os.path.abspath(__file__)))), "test_files", "lfric")


def _get_acc_data_line(fortran_reader, fortran_writer, source):
    '''Parse ``source``, apply ACCDataTrans to the first Loop and return the
    generated acc data directive line.'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent(source))
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    output = fortran_writer(psyir)
    return [line.strip() for line in output.splitlines()
            if "!$acc data" in line][0]


# Class ACCRegionDirective

class MyACCRegion(ACCRegionDirective):
    '''Concreate test class sub-classed from ACCRegionDirective.'''


def test_accregiondir_validate_global(fortran_reader):
    '''Check that the validate_global_constraints() method rejects PSyDataNode
    and CodeBlock nodes.'''
    accnode = MyACCRegion()
    cblock = fortran_reader.psyir_from_statement("write(*,*) 'hello'",
                                                 SymbolTable())
    accnode.dir_body.addchild(cblock)
    with pytest.raises(GenerationError) as err:
        accnode.validate_global_constraints()
    assert ("Cannot include CodeBlocks or calls to PSyData routines within "
            "OpenACC regions but found ['Fparser2CodeBlock'] within a region "
            "enclosed by an 'MyACCRegion'" in str(err.value))


def test_accregiondir_signatures():
    '''Test the signatures property of ACCRegionDirective.'''
    routine = Routine.create("test_prog")
    accnode = MyACCRegion()
    routine.addchild(accnode)
    bob = DataSymbol("bob", ScalarType.integer_type())
    richard = DataSymbol("richard", ScalarType.integer_type())
    routine.symbol_table.add(bob)
    accnode.dir_body.addchild(
        Assignment.create(lhs=Reference(bob),
                          rhs=Literal("1", ScalarType.integer_type())))
    accnode.dir_body.addchild(
        Assignment.create(lhs=Reference(bob),
                          rhs=Literal("1", ScalarType.integer_type())))
    accnode.dir_body.addchild(
        Assignment.create(lhs=Reference(bob),
                          rhs=Literal("1", ScalarType.integer_type())))
    accnode.dir_body.addchild(
        Assignment.create(lhs=Reference(bob),
                          rhs=Reference(richard)))
    # pylint: disable=unbalanced-tuple-unpacking
    reads, writes = accnode.signatures
    assert Signature("richard") in reads
    assert Signature("bob") in writes

# Class ACCEnterDataDirective start


def test_accenterdatadirective_init():
    ''' Test the constructor of ACCEnterDataDirective, and that it implements
    the ACCAsyncMixin'''
    _ = ACCEnterDataDirective()
    directive = ACCEnterDataDirective(async_queue=1)
    assert directive.async_queue == Literal("1", ScalarType.integer_type())


# (1/4) Method lower_to_language_level
def test_accenterdatadirective_lowering_1():
    '''Test that an OpenACC Enter Data directive, when added to a schedule
    with a single loop, raises the expected exception as there is no
    following OpenACC Parallel or OpenACC Kernels directive as at
    least one is required. This test uses the lfric API.

    '''
    API = "lfric"
    acc_enter_trans = ACCEnterDataTrans()
    _, info = parse(os.path.join(BASE_PATH, "1_single_invoke.f90"), api=API)
    psy = PSyFactory(api=API, distributed_memory=False).create(info)
    sched = psy.invokes.get('invoke_0_testkern_type').schedule
    acc_enter_trans.apply(sched)
    directive = sched.walk(ACCDirective)[0].lower_to_language_level()
    with pytest.raises(GenerationError) as excinfo:
        directive.begin_string()
    assert ("ACCEnterData directive did not find any data clauses. Perhaps "
            "there are no ACCParallel or ACCKernels directives within the "
            "region?" in str(excinfo.value))


# (2/4) Method lower_to_language_level
def test_accenterdatadirective_lowering_2():
    '''Test that an OpenACC Enter Data directive, when added to a schedule
    with multiple loops, raises the expected exception, as there is no
    following OpenACC Parallel or OpenACCKernels directive and at
    least one is required. This test uses the lfric API.

    '''
    API = "lfric"
    acc_enter_trans = ACCEnterDataTrans()
    _, info = parse(os.path.join(BASE_PATH, "1.2_multi_invoke.f90"), api=API)
    psy = PSyFactory(api=API, distributed_memory=False).create(info)
    sched = psy.invokes.get('invoke_0').schedule
    acc_enter_trans.apply(sched)
    with pytest.raises(GenerationError) as excinfo:
        str(psy.gen)
    assert ("ACCEnterData directive did not find any data clauses. Perhaps "
            "there are no ACCParallel or ACCKernels directives within the "
            "region?" in str(excinfo.value))


# (3/4) Method lower_to_language_level
@pytest.mark.parametrize("trans", [ACCParallelTrans, ACCKernelsTrans])
def test_accenterdatadirective_lowering_3(trans):
    '''Test that an OpenACC Enter Data directive, when added to a schedule
    with a single loop, produces the expected code (there should be
    "copy in" data as there is a following OpenACC parallel or kernels
    directive). This test uses the lfric API.

    '''
    API = "lfric"
    acc_trans = trans()
    acc_enter_trans = ACCEnterDataTrans()
    _, info = parse(os.path.join(BASE_PATH, "1_single_invoke.f90"), api=API)
    psy = PSyFactory(api=API, distributed_memory=False).create(info)
    sched = psy.invokes.get('invoke_0_testkern_type').schedule
    acc_trans.apply(sched.children)
    acc_enter_trans.apply(sched)
    code = str(psy.gen)
    assert (
        "    !$acc enter data copyin(f1_data,f2_data,m1_data,m2_data,"
        "map_w1,map_w2,map_w3,ndf_w1,ndf_w2,ndf_w3,nlayers_f1,"
        "undf_w1,undf_w2,undf_w3)\n" in code)


# (4/4) Method lower_to_language_level
@pytest.mark.parametrize("trans1,trans2",
                         [(ACCParallelTrans, ACCParallelTrans),
                          (ACCParallelTrans, ACCKernelsTrans),
                          (ACCKernelsTrans, ACCParallelTrans),
                          (ACCKernelsTrans, ACCKernelsTrans)])
def test_accenterdatadirective_lowering_4(trans1, trans2):
    '''Test that an OpenACC Enter Data directive, when added to a schedule
    with multiple loops and multiple OpenACC parallel and/or Kernel
    directives, produces the expected code (when the same argument is
    used in multiple loops there should only be one entry). This test
    uses the lfric API.

    '''
    API = "lfric"
    acc_trans1 = trans1()
    acc_trans2 = trans2()
    acc_enter_trans = ACCEnterDataTrans()
    _, info = parse(os.path.join(BASE_PATH, "1.2_multi_invoke.f90"), api=API)
    psy = PSyFactory(api=API, distributed_memory=False).create(info)
    sched = psy.invokes.get('invoke_0').schedule
    acc_trans1.apply([sched.children[1]])
    acc_trans2.apply([sched.children[0]])
    acc_enter_trans.apply(sched)
    code = str(psy.gen)
    assert (
        "    !$acc enter data copyin(f1_data,f2_data,f3_data,m1_data,"
        "m2_data,map_w1,map_w2,map_w3,ndf_w1,ndf_w2,ndf_w3,"
        "nlayers_f1,nlayers_f3,undf_w1,undf_w2,undf_w3)\n" in code)


def test_accenterdatadirective_create_clause(fortran_writer):
    '''Test that an ACCEnterDataDirective with an ACCCreateClause generates
    the expected code.'''
    routine = Routine.create("test")
    sym = DataSymbol("a", ScalarType.integer_type())
    routine.symbol_table.add(sym)
    directive = ACCEnterDataDirective(
        children=[ACCCreateClause(children=[Reference(sym)])])
    routine.addchild(directive)
    output = fortran_writer(routine)
    assert "!$acc enter data create(a)\n" in output


def test_accenterdatadirective_copyin_create_clauses(fortran_writer):
    '''Test that an ACCEnterDataDirective with both copyin and create
    clauses generates the expected code.'''
    routine = Routine.create("test")
    sym_a = DataSymbol("a", ScalarType.integer_type())
    sym_b = DataSymbol("b", ScalarType.integer_type())
    routine.symbol_table.add(sym_a)
    routine.symbol_table.add(sym_b)
    directive = ACCEnterDataDirective(children=[
        ACCCopyInClause(children=[Reference(sym_a)]),
        ACCCreateClause(children=[Reference(sym_b)])])
    routine.addchild(directive)
    output = fortran_writer(routine)
    assert "!$acc enter data copyin(a) create(b)\n" in output


def test_accenterdatadirective_create_clause_async(fortran_writer):
    '''Test that an ACCEnterDataDirective with create and async clauses
    generates the expected code.'''
    routine = Routine.create("test")
    sym = DataSymbol("a", ScalarType.integer_type())
    routine.symbol_table.add(sym)
    directive = ACCEnterDataDirective(
        children=[ACCCreateClause(children=[Reference(sym)])],
        async_queue=1)
    routine.addchild(directive)
    output = fortran_writer(routine)
    assert "!$acc enter data create(a) async(1)\n" in output


def test_accenterdatadirective_no_clauses(fortran_writer):
    '''Test that the legacy ACCEnterDataDirective with no clauses still
    raises an error if no signatures have been found.'''
    directive = ACCEnterDataDirective()
    with pytest.raises(GenerationError) as err:
        directive.begin_string()
    assert ("ACCEnterData directive did not find any data clauses"
            in str(err.value))


def test_accdatadirective_create_clause(fortran_reader, fortran_writer):
    '''Test that an ACCDataDirective accepts an ACCCreateClause and that it
    is included in the generated code.'''
    psyir = fortran_reader.psyir_from_source(
        "program test\n"
        "  integer :: i\n"
        "  integer, parameter :: n = 10\n"
        "  real, dimension(n) :: a, b\n"
        "  do i = 1, n\n"
        "    a(i) = b(i) + 1.0\n"
        "  end do\n"
        "end program test\n")
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    directive = psyir.walk(ACCDataDirective)[0]
    sym = loop.scope.symbol_table.lookup("a")
    directive.addchild(ACCCreateClause(children=[Reference(sym)]))
    output = fortran_writer(psyir)
    assert "!$acc data" in output
    assert "create(a)" in output


def test_accdatadirective_create_clause_update(fortran_reader, fortran_writer):
    '''Test that a create clause survives an update of an ACCDataDirective
    and that the symbol it covers is not also copied.'''
    psyir = fortran_reader.psyir_from_source(
        "program test\n"
        "  integer :: i\n"
        "  integer, parameter :: n = 10\n"
        "  real, dimension(n) :: a, b\n"
        "  do i = 1, n\n"
        "    a(i) = b(i) + 1.0\n"
        "  end do\n"
        "end program test\n")
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    directive = psyir.walk(ACCDataDirective)[0]
    sym = loop.scope.symbol_table.lookup("a")
    directive.addchild(ACCCreateClause(children=[Reference(sym)]))
    # Force regeneration of the data-movement clauses.
    directive.update_signal()
    assert len(directive.walk(ACCCreateClause)) == 1
    output = fortran_writer(psyir)
    data_line = [line for line in output.splitlines()
                 if "!$acc data" in line][0]
    assert "create(a)" in data_line
    assert "copyin(b)" in data_line
    assert "copyout(a)" not in data_line
    assert "copy(a)" not in data_line


def test_accenterdatadirective_validate_child():
    '''Check that only copyin, create and async clauses are accepted by an
    ACCEnterDataDirective.'''
    directive = ACCEnterDataDirective()
    sym = DataSymbol("a", ScalarType.integer_type())
    with pytest.raises(GenerationError):
        directive.addchild(ACCCopyOutClause(children=[Reference(sym)]))
    with pytest.raises(GenerationError):
        directive.addchild(Return())
    # Permitted.
    directive.addchild(ACCCopyInClause(children=[Reference(sym)]))
    directive.addchild(ACCCreateClause(children=[Reference(sym)]))


def test_accenterdatadirective_lowering_clauses(fortran_reader,
                                                fortran_writer):
    '''Test that lowering an ACCEnterDataDirective creates an ACCCopyInClause
    with lexicographically expanded structure prefixes and is idempotent.'''
    psyir = fortran_reader.psyir_from_source(
        "subroutine test()\n"
        "  type :: t\n"
        "    integer :: b\n"
        "  end type\n"
        "  type(t) :: s\n"
        "  real :: a(10), b(10)\n"
        "  integer :: i\n"
        "  do i = 1, 10\n"
        "    a(i) = b(i)\n"
        "    s%b = i\n"
        "  end do\n"
        "end subroutine\n")
    routine = psyir.walk(Routine)[0]
    ACCKernelsTrans().apply(routine.children[0])
    directive = ACCEnterDataDirective()
    routine.addchild(directive)
    directive.lower_to_language_level()
    assert len(directive.clauses) == 1
    clause = directive.clauses[0]
    assert isinstance(clause, ACCCopyInClause)
    assert [ref.get_signature_and_indices()[0] for ref in clause.children] == [
        Signature(name) for name in ("a", "b", "i", "s", "s%b")]
    assert directive.begin_string() == "acc enter data"
    output = fortran_writer(routine)
    assert "!$acc enter data copyin(a,b,i,s,s%b)\n" in output
    # A second lowering must not add another copyin clause.
    directive.lower_to_language_level()
    assert len(directive.clauses) == 1


def test_accenterdatadirective_lowering_create_async(fortran_reader,
                                                     fortran_writer):
    '''Test that an explicit create clause is retained, excludes covered
    symbols from the generated copyin and that clauses are ordered copyin,
    create, async.'''
    psyir = fortran_reader.psyir_from_source(
        "subroutine test()\n"
        "  type :: t\n"
        "    integer :: b\n"
        "  end type\n"
        "  type(t) :: s\n"
        "  real :: a(10), b(10)\n"
        "  integer :: i\n"
        "  do i = 1, 10\n"
        "    a(i) = b(i)\n"
        "    s%b = i\n"
        "  end do\n"
        "end subroutine\n")
    routine = psyir.walk(Routine)[0]
    ACCKernelsTrans().apply(routine.children[0])
    ref = None
    for candidate in routine.walk(Reference):
        if (candidate.get_signature_and_indices()[0] ==
                Signature("s%b")):
            ref = candidate
            break
    assert ref is not None
    create_clause = ACCCreateClause(children=[ref.copy()])
    directive = ACCEnterDataDirective(
        children=[create_clause], async_queue=1)
    routine.addchild(directive)
    directive.lower_to_language_level()
    assert [type(clause) for clause in directive.clauses] == [
        ACCCopyInClause, ACCCreateClause, ACCAsyncQueueClause]
    copyin = directive.clauses[0]
    assert [ref.get_signature_and_indices()[0]
            for ref in copyin.children] == [
        Signature(name) for name in ("a", "b", "i")]
    output = fortran_writer(routine)
    assert ("!$acc enter data copyin(a,b,i) create(s%b) async(1)\n"
            in output)


def test_accenterdatadirective_explicit_copyin(fortran_reader,
                                               fortran_writer):
    '''Test that an explicit copyin clause suppresses synthesis of another
    copyin clause during lowering.'''
    psyir = fortran_reader.psyir_from_source(
        "subroutine test()\n"
        "  real :: a(10), b(10)\n"
        "  integer :: i\n"
        "  do i = 1, 10\n"
        "    a(i) = b(i)\n"
        "  end do\n"
        "end subroutine\n")
    routine = psyir.walk(Routine)[0]
    ACCKernelsTrans().apply(routine.children[0])
    sym_a = routine.symbol_table.lookup("a")
    copyin = ACCCopyInClause(children=[Reference(sym_a)])
    directive = ACCEnterDataDirective(children=[copyin])
    routine.addchild(directive)
    directive.lower_to_language_level()
    assert len(directive.clauses) == 1
    assert directive.clauses[0] is copyin
    output = fortran_writer(routine)
    assert "!$acc enter data copyin(a)\n" in output


def test_accenterdatadirective_lowering_all_created(fortran_reader,
                                                   fortran_writer):
    '''Test that lowering does not add a copyin clause when every signature
    is covered by an explicit create clause.'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent("""
        subroutine test()
          real :: a(10), b(10)
          integer :: i
          do i = 1, 10
            a(i) = b(i)
          end do
        end subroutine
        """))
    routine = psyir.walk(Routine)[0]
    ACCKernelsTrans().apply(routine.children[0])
    refs = [Reference(routine.symbol_table.lookup(name))
            for name in ("a", "b", "i")]
    create = ACCCreateClause(children=refs)
    directive = ACCEnterDataDirective(children=[create])
    routine.addchild(directive)
    directive.lower_to_language_level()
    assert directive.clauses == (create,)
    assert "!$acc enter data create(a,b,i)\n" in fortran_writer(routine)


def test_accenterdatadirective_lowering_no_compute_directives(fortran_writer):
    '''Test that lowering an enter data directive when there are no compute
    directives does not add a copyin clause.'''
    routine = Routine.create("test")
    sym = DataSymbol("a", ScalarType.integer_type())
    routine.symbol_table.add(sym)
    create = ACCCreateClause(children=[Reference(sym)])
    directive = ACCEnterDataDirective(children=[create])
    routine.addchild(directive)
    directive.lower_to_language_level()
    assert directive.clauses == (create,)
    empty = ACCEnterDataDirective()
    routine.addchild(empty)
    empty.lower_to_language_level()
    assert not empty.clauses
    # Empty data clauses are dropped during lowering.
    with_empty = ACCEnterDataDirective(
        children=[ACCCopyInClause(), ACCCreateClause()])
    routine.addchild(with_empty)
    with_empty.lower_to_language_level()
    assert not with_empty.clauses


def test_accenterdatadirective_lowering_missing_symbol(
        fortran_reader, monkeypatch):
    '''Test that lowering raises a clear error when a required signature
    has no corresponding symbol in the symbol table.'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent("""
        subroutine test()
          real :: a(10)
          integer :: i
          do i = 1, 10
            a(i) = i
          end do
        end subroutine
        """))
    routine = psyir.walk(Routine)[0]
    ACCKernelsTrans().apply(routine.children[0])
    monkeypatch.setattr(
        ACCKernelsDirective, "signatures",
        property(lambda self: ({Signature("missing")},)))
    directive = ACCEnterDataDirective()
    routine.addchild(directive)
    with pytest.raises(GenerationError) as err:
        directive.lower_to_language_level()
    assert ("ACCEnterData directive could not find a symbol for 'missing' "
            "in the symbol table." in str(err.value))


@pytest.mark.parametrize("children, async_queue", [
    ([], 1),
    ([ACCCopyInClause()], False),
    ([ACCCreateClause()], False),
])
def test_accenterdatadirective_no_data_clause(children, async_queue):
    '''Test that an enter data directive with only async or empty clauses
    raises a GenerationError.'''
    directive = ACCEnterDataDirective(children=children,
                                      async_queue=async_queue)
    with pytest.raises(GenerationError) as err:
        directive.begin_string()
    assert ("ACCEnterData directive did not find any data clauses"
            in str(err.value))


def test_accdatadirective_create_clause_structure(fortran_reader,
                                                  fortran_writer, tmpdir):
    '''Check that a create clause on a structure component is handled
    without treating the clause itself as an access and that only the
    covered component (not the whole structure) is removed from the copy
    clauses.'''
    psyir = fortran_reader.psyir_from_source(
        "program dtype_read\n"
        "integer, parameter :: jpj = 10\n"
        "type :: grid_type\n"
        "  real, allocatable :: data(:)\n"
        "end type grid_type\n"
        "type :: fld_type\n"
        "  type(grid_type), allocatable :: grid(:)\n"
        "end type fld_type\n"
        "type(fld_type), dimension(5) :: small_holding\n"
        "real, dimension(jpj) :: sto_tmp\n"
        "integer :: ji, jf\n"
        "real, dimension(jpj) :: sfactor\n"
        "sfactor(:) = 0.1\n"
        "sto_tmp(:) = 0.0\n"
        "jf = 3\n"
        "do ji = 1,jpj\n"
        "  sto_tmp(ji) = sto_tmp(ji) + small_holding(3)%grid(jf)%data(ji)\n"
        "  sto_tmp(ji) = sfactor * sto_tmp(ji)\n"
        "end do\n"
        "end program dtype_read\n")
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    directive = psyir.walk(ACCDataDirective)[0]
    # The 'small_holding(3)%grid' component reference.
    grid_ref = None
    for ref in psyir.walk(Reference):
        if ref.get_signature_and_indices()[0] == Signature(
                "small_holding%grid"):
            grid_ref = ref
            break
    assert grid_ref is not None
    directive.addchild(ACCCreateClause(children=[grid_ref.copy()]))
    # Must not raise: the clause is not a body access.
    output = fortran_writer(psyir)
    data_line = [line for line in output.splitlines()
                 if "!$acc data" in line][0]
    # The root object is still copied in.
    assert "copyin(sfactor,small_holding,sto_tmp)" in data_line
    # The created component and its members are not copied in.
    copyin_clause = data_line.split("copyin")[1].split(")")[0]
    assert "grid" not in copyin_clause
    assert "create(small_holding(3)%grid)" in data_line
    assert Compile(tmpdir).string_compiles(output)


@pytest.mark.parametrize("source, expected", [
    # Read-only local automatic array.
    ("""
     subroutine test()
       real :: a(10), b(10)
       integer :: i
       do i = 1, 10
         b(i) = a(i)
       end do
     end subroutine
     """, "!$acc data copyin(a) create(b)"),
    # Read-write local automatic array read after the region.
    ("""
     subroutine test()
       real :: a(10)
       integer :: i, x
       do i = 1, 10
         a(i) = a(i) + 1.0
       end do
       x = int(a(1))
     end subroutine
     """, "!$acc data copy(a)"),
    # Read-write local automatic array not escaping the region.
    ("""
     subroutine test()
       real :: a(10)
       integer :: i
       do i = 1, 10
         a(i) = a(i) + 1.0
       end do
     end subroutine
     """, "!$acc data copyin(a)"),
    # Write-only local automatic array read after the region.
    ("""
     subroutine test()
       real :: a(10)
       integer :: i, x
       do i = 1, 10
         a(i) = i
       end do
       x = int(a(1))
     end subroutine
     """, "!$acc data copyout(a)"),
    # Write-only local automatic array not escaping the region.
    ("""
     subroutine test()
       real :: a(10)
       integer :: i
       do i = 1, 10
         a(i) = i
       end do
     end subroutine
     """, "!$acc data create(a)"),
    # Dummy argument: conservative copyout.
    ("""
     subroutine test(a)
       real :: a(10)
       integer :: i
       do i = 1, 10
         a(i) = i
       end do
     end subroutine
     """, "!$acc data copyout(a)"),
    # Static local symbol: conservative copyout.
    ("""
     subroutine test()
       real, save :: a(10)
       integer :: i
       do i = 1, 10
         a(i) = i
       end do
     end subroutine
     """, "!$acc data copyout(a)"),
    # Module/global symbol: conservative copyout.
    ("""
     module test_mod
       real :: a(10)
     contains
       subroutine test()
         integer :: i
         do i = 1, 10
           a(i) = i
         end do
       end subroutine
     end module
     """, "!$acc data copyout(a)"),
    # Calls after the region reading/writing arrays require copyout/copy.
    ("""
     subroutine test()
       real :: a(10), b(10)
       integer :: i
       do i = 1, 10
         a(i) = i
         b(i) = b(i) + 1.0
       end do
       call consume(a)
       call consume(b)
     end subroutine
     subroutine consume(x)
       real, intent(inout) :: x(10)
     end subroutine
     """, "!$acc data copyout(a) copy(b)"),
])
def test_accdatadirective_automatic_classification(
        fortran_reader, fortran_writer, source, expected):
    '''Test the automatic classification of data clauses based on definition
    use chains.'''
    assert (_get_acc_data_line(fortran_reader, fortran_writer, source) ==
            expected)


def test_accdatadirective_loop_duc(fortran_reader, fortran_writer):
    '''Test that DUC analysis handles a data region inside a loop where the
    written array is read later in the same loop iteration.'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent("""
        subroutine test()
          real :: a(10), b(10)
          integer :: i, j
          do j = 1, 5
            do i = 1, 10
              a(i) = i
            end do
            b(j) = a(1)
          end do
        end subroutine
        """))
    inner = [loop for loop in psyir.walk(Loop)
             if loop.variable.name == "i"][0]
    ACCDataTrans().apply(inner)
    output = fortran_writer(psyir)
    assert "!$acc data copyout(a)" in output


@pytest.mark.parametrize("source, expected", [
    ("""
     subroutine test()
       type :: t
         integer :: b
         integer :: c
       end type
       type(t) :: a
       integer :: i, x
       do i = 1, 10
         a%b = i
         x = a%c
       end do
     end subroutine
     """, "!$acc data copyin(a,a%c) create(a%b)"),
    ("""
     subroutine test()
       type :: t
         integer :: b
         integer :: c
       end type
       type(t) :: a
       integer :: i, x
       do i = 1, 10
         a%b = i
         x = a%c
       end do
       x = a%b
     end subroutine
     """, "!$acc data copyin(a%c) copyout(a%b) copy(a)"),
])
def test_accdatadirective_automatic_structure_classification(
        fortran_reader, fortran_writer, tmpdir, source, expected):
    '''Test automatic classification of structure component accesses.'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent(source))
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    code = fortran_writer(psyir)
    data_line = [line.strip() for line in code.splitlines()
                 if "!$acc data" in line][0]
    assert data_line == expected
    assert Compile(tmpdir).string_compiles(code)


def test_accdatadirective_auto_create_regeneration(
        fortran_reader, fortran_writer):
    '''Test that auto-generated create clauses are marked, not duplicated by
    repeated updates, and removed when the body changes so that a copyout is
    required.'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent("""
        subroutine test()
          real :: a(10)
          integer :: i, x
          do i = 1, 10
            a(i) = i
          end do
        end subroutine
        """))
    routine = psyir.walk(Routine)[0]
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    directive = psyir.walk(ACCDataDirective)[0]
    output = fortran_writer(psyir)
    assert "!$acc data create(a)" in output
    assert len(directive.clauses) == 1
    assert getattr(directive.clauses[0], "_auto_generated", False)
    directive.update_signal()
    directive.update_signal()
    assert len(directive.clauses) == 1
    assert "!$acc data create(a)" in fortran_writer(psyir)
    # Add a read after the region and regenerate: the auto create must be
    # replaced by a copyout.
    stmt = fortran_reader.psyir_from_statement(
        "x = int(a(1))", routine.symbol_table)
    routine.addchild(stmt)
    directive.update_signal()
    assert not directive.walk(ACCCreateClause)
    assert "!$acc data copyout(a)" in fortran_writer(psyir)


def test_accdatadirective_explicit_create_override(
        fortran_reader, fortran_writer):
    '''Test that an explicit create clause is retained, excludes covered
    symbols from auto copy clauses, is not duplicated and is not confused with
    an auto-generated create clause.'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent("""
        subroutine test(a)
          real :: a(10), b(10)
          integer :: i, x
          do i = 1, 10
            b(i) = a(i)
          end do
        end subroutine
        """))
    routine = psyir.walk(Routine)[0]
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    directive = psyir.walk(ACCDataDirective)[0]
    assert "!$acc data copyin(a) create(b)" in fortran_writer(psyir)
    sym_a = routine.symbol_table.lookup("a")
    explicit = ACCCreateClause(children=[Reference(sym_a)])
    directive.addchild(explicit)
    assert "!$acc data create(a) create(b)" in fortran_writer(psyir)
    directive.update_signal()
    directive.update_signal()
    assert len(directive.clauses) == 2
    assert directive.clauses[0] is explicit
    assert "!$acc data create(a) create(b)" in fortran_writer(psyir)
    # Add a read of 'b' after the region: only the auto-generated create for
    # 'b' is removed, while the explicit create for 'a' survives.
    stmt = fortran_reader.psyir_from_statement(
        "x = int(b(1))", routine.symbol_table)
    routine.addchild(stmt)
    directive.update_signal()
    assert directive.clauses[0] is explicit
    assert not directive.walk(ACCCopyInClause)
    assert "!$acc data create(a) copyout(b)" in fortran_writer(psyir)


def test_accdatadirective_signature_needs_out_edge_cases(fortran_reader):
    '''Test defensive branches of _signature_needs_out() and
    update_parent_symbol_table(None).'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent("""
        subroutine test()
          type :: t
            integer :: b
          end type
          type(t) :: a
          integer :: i
          do i = 1, 10
            a%b = i
          end do
        end subroutine
        """))
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    directive = psyir.walk(ACCDataDirective)[0]
    ref = None
    for candidate in psyir.walk(Reference):
        if candidate.get_signature_and_indices()[0] == Signature("a%b"):
            ref = candidate
            break
    assert ref is not None
    # Missing root symbol is conservative.
    assert directive._signature_needs_out(
        Signature("missing"), {}, VariablesAccessMap())
    # A structure prefix not present in the body accesses and with no
    # descendant in the classification dict is conservative.
    assert directive._signature_needs_out(
        Signature("a%b"), {Signature("a%b"): ref}, VariablesAccessMap())
    # A signature with no write access in the body is conservative.
    accesses = VariablesAccessMap()
    accesses.add_access(Signature("a%b"), AccessType.READ, ref)
    assert directive._signature_needs_out(
        Signature("a%b"), {Signature("a%b"): ref}, accesses)
    # A non-Reference write access (e.g. a Call) is conservative.
    accesses = VariablesAccessMap()
    literal = Literal("1", ScalarType.integer_type())
    accesses.add_access(Signature("a%b"), AccessType.WRITE, literal)
    assert directive._signature_needs_out(
        Signature("a%b"), {Signature("a%b"): ref}, accesses)
    # A None new parent is handled without regenerating.
    directive.update_parent_symbol_table(None)


def test_accdatadirective_update_parent_symbol_table_disabled(
        fortran_reader, fortran_writer):
    '''Test that data clauses are preserved when the new parent has tree
    updates disabled (e.g. during copying or construction).'''
    psyir = fortran_reader.psyir_from_source(textwrap.dedent("""
        subroutine test()
          real :: a(10)
          integer :: i
          do i = 1, 10
            a(i) = a(i) + 1.0
          end do
        end subroutine
        """))
    loop = psyir.walk(Loop)[0]
    ACCDataTrans().apply(loop)
    original = fortran_writer(psyir)
    assert "!$acc data copyin(a)" in original
    copied = psyir.copy()
    assert fortran_writer(copied) == original
    # Also exercise attaching the directive during construction of a parent
    # whose tree updates are disabled.
    directive = psyir.walk(ACCDataDirective)[0].detach()
    clauses = list(directive.clauses)
    parent = Schedule(children=[directive])
    assert list(directive.clauses) == clauses
    assert directive.parent is parent


# Class ACCLoopDirective start

def test_accloopdirective_node_str_default(monkeypatch):
    '''
    Test the node_str() method of ACCLoopDirective node with default arguments.
    '''
    directive = ACCLoopDirective()

    # Mock the coloured name as this is tested elsewhere
    monkeypatch.setattr(directive, "coloured_name",
                        lambda x: "ACCLoopDirective")

    # Default value output
    expected = ("ACCLoopDirective[sequential=False,gang=False,vector=False,"
                "collapse=None,independent=True]")
    assert directive.node_str() == expected
    assert str(directive) == expected


def test_accloopdirective_node_str_nondefault(monkeypatch):
    '''
    Test the node_str() method of ACCLoopDirective node with non-default
    arguments.
    '''
    directive = ACCLoopDirective(
        sequential=False, collapse=2, independent=False, gang=True, vector=True
    )

    # Mock the coloured name as this is tested elsewhere
    monkeypatch.setattr(directive, "coloured_name",
                        lambda x: "ACCLoopDirective")

    # Non-default value output
    expected = ("ACCLoopDirective[sequential=False,gang=True,vector=True,"
                "collapse=2,independent=False]")
    assert directive.node_str() == expected
    assert str(directive) == expected

    # Non-default value output
    directive._sequential = True
    directive._gang = False
    directive._vector = False
    expected = ("ACCLoopDirective[sequential=True,gang=False,vector=False,"
                "collapse=2,independent=False]")
    assert directive.node_str() == expected
    assert str(directive) == expected


def test_accloopdirective_inconsistent_clause_error():
    '''
    Test the ACCLoopDirective constructor raises a ValueError if inconsistent
    clause arguments are passed.
    '''
    for kwargs in ({"gang": True}, {"vector": True}):
        with pytest.raises(ValueError) as err:
            _ = ACCLoopDirective(sequential=True, **kwargs)
        assert ("The OpenACC seq clause cannot be used in conjunction with the"
                " gang or vector clauses." in str(err.value))


def test_accloopdirective_collapse_getter_and_setter():
    ''' Test the ACCLoopDirective collapse property setter and getter.'''
    target = ACCLoopDirective()
    assert target.collapse is None
    target.collapse = 3
    assert target.collapse == 3
    target.collapse = None
    assert target.collapse is None

    with pytest.raises(ValueError) as err:
        target.collapse = 0
    assert ("The ACCLoopDirective collapse clause must be a positive integer "
            "or None, but value '0' has been given." in str(err.value))

    with pytest.raises(TypeError) as err:
        target.collapse = 'a'
    assert ("The ACCLoopDirective collapse clause must be a positive integer "
            "or None, but value 'a' has been given." in str(err.value))


def test_accloopdirective_equality():
    ''' Test the __eq__ method of ACCLoopDirective node. '''
    # We need to manually set the same SymbolTable instance in both directives
    # for their equality to be True
    symboltable = SymbolTable()
    directive1 = ACCLoopDirective()
    directive2 = ACCLoopDirective()
    directive1.children[0]._symbol_table = symboltable
    directive2.children[0]._symbol_table = symboltable
    assert directive1 == directive2

    # Check equality fails when collapse is different
    directive2._collapse = 2
    assert directive1 != directive2

    # Check equality fails when independent is different
    directive2._collapse = directive1.collapse
    directive2._independent = False
    assert directive1 != directive2

    # Check equality fails when sequential is different
    directive2._independent = directive1.independent
    directive2._sequential = not directive1._sequential
    assert directive1 != directive2

    # Check equality fails when gang is different
    directive2._sequential = directive1.sequential
    directive2._gang = not directive1._gang
    assert directive1 != directive2

    # Check equality fails when vector is different
    directive2._gang = directive1.gang
    directive2._vector = not directive1._vector
    assert directive1 != directive2


def test_accloopdirective_validate(fortran_reader):
    '''
    Check the validate_global_constraints method of ACCLoopDirective. For
    an ACC loop to validate, it must either be within an 'ACC parallel/kernels'
    region or in a routine with an 'ACC routine' directive.

    '''
    code = '''\
subroutine my_sub()
  implicit none
  real, dimension(10,10) :: var
  integer :: ji, jj
  do jj = 1, 10
    do ji = 1, 10
      var(ji,jj) = ji + jj
    end do
  end do
end subroutine my_sub'''
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Add an orphan ACC loop directive.
    acclooptrans = ACCLoopTrans()
    acclooptrans.apply(routine[0])
    # This should be rejected.
    with pytest.raises(GenerationError) as err:
        routine[0].validate_global_constraints()
    assert ("ACCLoopDirective in routine 'my_sub' must either have an "
            "ACCParallelDirective or ACCKernelsDirective as an ancestor in "
            "the Schedule or the routine must contain an ACCRoutineDirective."
            in str(err.value))
    # Add an ACCRoutineDirective.
    accrtrans = ACCRoutineTrans()
    accrtrans.apply(routine)
    routine[0].validate_global_constraints()
    # Remove the ACCRoutineDirective.
    routine.children.pop(index=0)
    with pytest.raises(GenerationError) as err:
        routine[0].validate_global_constraints()
    # Add an ACC Parallel region
    accptrans = ACCParallelTrans()
    accptrans.apply(routine.children)
    routine[0].validate_global_constraints()

# Class ACCLoopDirective end


# Class ACCKernelsDirective start

# (1/1) Method __init__
def test_acckernelsdirective_init():
    '''Test an ACCKernelsDirective can be created and that the optional
    arguments are set and can be set as expected.

    '''
    directive = ACCKernelsDirective()
    assert directive._default_present
    assert directive.parent is None
    assert len(directive.children) == 1
    assert isinstance(directive.children[0], Schedule)
    directive = ACCKernelsDirective(default_present=False)
    assert not directive._default_present


# (1/1) Method lower_to_language_level
@pytest.mark.parametrize("default_present", [False, True])
def test_acckernelsdirective_lowering(default_present):
    '''Check that the lower_to_language_level method in the ACCKernelsDirective
    class generates the expected code. Use the lfric API.

    '''
    API = "lfric"
    _, info = parse(os.path.join(BASE_PATH, "1_single_invoke.f90"), api=API)
    psy = PSyFactory(api=API, distributed_memory=False).create(info)
    sched = psy.invokes.get('invoke_0_testkern_type').schedule

    trans = ACCKernelsTrans()
    trans.apply(sched, {"default_present": default_present})

    code = str(psy.gen)
    string = ""
    if default_present:
        string = " default(present)"
    assert (
        f"    !$acc kernels{string}\n"
        f"    do cell = loop0_start, loop0_stop, 1\n" in code)
    assert (
        "    enddo\n"
        "    !$acc end kernels\n" in code)


def test_acckerneldirective_equality():
    ''' Test the __eq__ method of ACCKernelsDirective node. '''
    # We need to manually set the same SymbolTable instance in both directives
    # for their equality to be True
    symboltable = SymbolTable()
    directive1 = ACCKernelsDirective()
    directive2 = ACCKernelsDirective()
    directive1.children[0]._symbol_table = symboltable
    directive2.children[0]._symbol_table = symboltable
    assert directive1 == directive2

    # Check equality fails when default_present is different
    directive2._default_present = not directive1._default_present
    assert directive1 != directive2

# Class ACCRoutineDirective


def test_acc_routine_directive_constructor_and_strings():
    ''' Test the ACCRoutineDirective constructor and its output
    strings.'''
    target = ACCRoutineDirective()
    # Defaults to sequential.
    assert target.begin_string() == "acc routine seq"
    assert str(target) == "ACCRoutineDirective[]"

    target2 = ACCRoutineDirective("VECTOR")
    assert target2.parallelism == "vector"
    assert target2.begin_string() == "acc routine vector"
    target3 = ACCRoutineDirective("GANG")
    assert target3.parallelism == "gang"
    target4 = ACCRoutineDirective("WORKER")
    assert target4.parallelism == "worker"


def test_acc_routine_parallelism():
    ''' Test the ACCRoutineDirective parallelism property. '''
    target = ACCRoutineDirective()
    assert target.parallelism == "seq"
    target.parallelism = "vector"
    assert target.parallelism == "vector"
    with pytest.raises(TypeError) as einfo:
        target.parallelism = 1
    assert ("Expected a str to specify the level of parallelism but got 'int'"
            in str(einfo.value))
    with pytest.raises(ValueError) as einfo:
        target.parallelism = "sequential"
    assert ("Expected one of ['gang', 'seq', 'vector', 'worker'] for the level"
            " of parallelism but got 'sequential'" in str(einfo.value))

# Class ACCUpdateDirective


def test_accupdatedirective_init():
    ''' Test the constructor of ACCUpdateDirective node. '''

    # Check argument validations
    with pytest.raises(TypeError) as err:
        _ = ACCUpdateDirective({"invalid"}, "host")
    assert ("The ACCUpdateDirective signatures argument must be a "
            "set of signatures but got {'str'}"
            in str(err.value))

    sig = {Signature("x")}
    with pytest.raises(ValueError) as err:
        _ = ACCUpdateDirective(sig, "invalid")
    assert ("The ACCUpdateDirective direction argument must be a string with "
            "any of the values in '('self', 'host', 'device')' but found "
            "'invalid'." in str(err.value))

    with pytest.raises(TypeError) as err:
        _ = ACCUpdateDirective(sig, "host", if_present=1)
    assert ("The ACCUpdateDirective if_present argument must be a "
            "boolean but got int"
            in str(err.value))

    # Successful init
    directive = ACCUpdateDirective(sig, "host")
    assert directive.sig_set == sig
    assert directive.direction == "host"
    assert directive.if_present is True

    directive = ACCUpdateDirective(sig, "host", if_present=False)
    assert directive.if_present is False
    assert directive.async_queue is False

    directive = ACCUpdateDirective(sig, "host", async_queue=True)
    assert directive.async_queue is True

    directive = ACCUpdateDirective(sig, "host", async_queue=1)
    assert directive.async_queue.value == "1"

    directive = ACCUpdateDirective(sig, "host",
                                   async_queue=Reference(Symbol("var")))
    assert directive.async_queue == Reference(Symbol("var"))


def test_accupdatedirective_begin_string():
    ''' Test the begin_string method of ACCUpdateDirective. '''

    sig = {Signature("x")}
    directive_host = ACCUpdateDirective(sig, "host", if_present=False)
    directive_device = ACCUpdateDirective(sig, "device")
    directive_empty = ACCUpdateDirective(set(), "host", if_present=False)

    assert directive_host.begin_string() == "acc update host(x)"
    assert directive_device.begin_string() == "acc update if_present device(x)"

    with pytest.raises(GenerationError) as err:
        directive_empty.begin_string()
    assert ("ACCUpdate directive did not find any data to update."
            in str(err.value))


def test_accupdatedirective_equality():
    ''' Test the __eq__ method of ACCUpdateDirective node. '''
    sig = {Signature("x")}
    directive1 = ACCUpdateDirective(sig, "device")
    directive2 = ACCUpdateDirective(sig, "device")
    assert directive1 == directive2

    # Check equality fails when different signatures
    directive3 = ACCUpdateDirective({Signature("t")}, "device")
    assert directive1 != directive3

    # Check equality fails when different directions
    directive4 = ACCUpdateDirective(sig, "host")
    assert directive1 != directive4

    # Check equality fails when different if_present settings
    directive5 = ACCUpdateDirective(sig, "device", if_present=False)
    assert directive1 != directive5


# Class ACCWaitDirective

def test_accwaitdirective_init():
    '''Test init of ACCWaitDirective.'''

    directive1 = ACCWaitDirective(None)
    assert directive1.wait_queue is None

    directive2 = ACCWaitDirective(0)
    assert directive2.wait_queue == 0

    directive3 = ACCWaitDirective(1)
    assert directive3.wait_queue == 1

    directive4 = ACCWaitDirective(Reference(Symbol("variable_name")))
    assert directive4.wait_queue == Reference(Symbol("variable_name"))

    with pytest.raises(TypeError) as error:
        _ = ACCWaitDirective(3.5)
    assert 'Invalid value type as wait_group' in str(error)


def test_accwaitdirective_begin_string():
    '''Test begin_string of ACCWaitDirective.'''

    directive1 = ACCWaitDirective(None)
    assert directive1.begin_string() == "acc wait"

    directive2 = ACCWaitDirective(1)
    assert directive2.begin_string() == "acc wait (1)"

    directive3 = ACCWaitDirective(Reference(Symbol("variable_name")))
    assert directive3.begin_string() == "acc wait (variable_name)"


def test_accwaitdirective_eq():
    '''Test the __eq__ implementation of ACCWaitDirective.'''

    # build some
    directive1 = ACCWaitDirective(1)
    directive2 = ACCWaitDirective(1)
    directive3 = ACCWaitDirective(Reference(Symbol('stream1')))

    # check equality
    assert directive1 == directive2
    assert not (directive1 == directive3)

# async keyword on all classes


@pytest.mark.parametrize("directive_type",
                         [ACCKernelsDirective, ACCParallelDirective,
                          ACCUpdateDirective])
def test_directives_async_queue(directive_type, fortran_writer):
    '''Validate the various usage of async_queue parameter'''

    # args
    args = []
    if directive_type == ACCUpdateDirective:
        args = [[Signature('x')], 'host']

    # set value at init
    directive = directive_type(*args, async_queue=1)

    # check initial status
    assert directive.async_queue.value == "1"
    assert 'async(1)' in fortran_writer(directive).split('\n')[0]

    # change value to true
    directive.async_queue = True
    assert directive.async_queue is True
    assert 'async' in fortran_writer(directive).split('\n')[0]

    # change value to False
    directive.async_queue = False
    assert directive.async_queue is False
    assert 'async' not in fortran_writer(directive).split('\n')[0]

    # change value afterward
    directive.async_queue = Reference(Symbol("stream"))
    assert directive.async_queue == Reference(Symbol("stream"))
    assert 'async(stream)' in fortran_writer(directive).split('\n')[0]

    # Value is a PSyIR expression
    directive.async_queue = BinaryOperation.create(
        BinaryOperation.Operator.ADD,
        Literal("1", ScalarType.integer_type()),
        Reference(Symbol("stream")))
    assert 'async(1 + stream)' in fortran_writer(directive).split('\n')[0]

    # put wrong type
    with pytest.raises(TypeError) as error:
        directive.async_queue = 3.5
    assert "Invalid async_queue" in str(error)


def test_mixin_constructor_error():
    '''
    Check constructor with an unexpected value type (float instead of int)

    '''
    with pytest.raises(TypeError) as error:
        _ = ACCAsyncMixin(3.5)

    assert ("Invalid async_queue value, expected DataNode, integer "
            "or bool, got : 3.5" in str(error))


def test_accdatadirective_update_data_movement_clauses(fortran_reader,
                                                       fortran_writer):
    '''Test that the data movement clauses are constructed correctly for the
    ACCDataDirective class and that they are updated appropriately when the
    tree beneath them is changed.

    '''
    psyir = fortran_reader.psyir_from_source(
        "program dtype_read\n"
        "use field_mod, only: fld_type\n"
        "integer, parameter :: jpj = 10\n"
        "type(fld_type), dimension(5) :: small_holding\n"
        "real, dimension(jpj) :: sto_tmp\n"
        "integer :: ji, jf\n"
        "real, dimension(jpj) :: sfactor\n"
        "sfactor(:) = 0.1\n"
        "sto_tmp(:) = 0.0\n"
        "jf = 3\n"
        "do ji = 1,jpj\n"
        "  sto_tmp(ji) = sto_tmp(ji) + small_holding(3)%grid(jf)%data(ji)\n"
        "  sto_tmp(ji) = sfactor * sto_tmp(ji)\n"
        "end do\n"
        "end program dtype_read\n")
    loop = psyir.walk(Loop)[0]
    dtrans = ACCDataTrans()
    dtrans.apply(loop)
    output = fortran_writer(psyir)
    expected = ("!$acc data copyin(sfactor,small_holding,"
                "small_holding(3)%grid,small_holding(3)%grid(jf)%data,"
                "sto_tmp)")
    assert expected in output
    # Check that calling update_signal() explicitly has no effect as the tree
    # has not changed.
    loop.update_signal()
    output = fortran_writer(psyir)
    assert expected in output
    # Now remove the second statement from the loop body.
    del loop.loop_body.children[1]
    output = fortran_writer(psyir)
    # 'sfactor' should have been removed from the copyin()
    assert ("!$acc data copyin(small_holding,small_holding(3)%grid,"
            "small_holding(3)%grid(jf)%data,sto_tmp)" in output)


def test_accparalleldirective():
    '''
    Test the ACCParallelDirective constructors, property getters and
    setters and string methods.
    '''

    # It can be created
    accpar = ACCParallelDirective()
    assert isinstance(accpar, ACCParallelDirective)
    assert accpar._default_present is True

    # Also without default(present)
    accpar2 = ACCParallelDirective(default_present=False)
    assert isinstance(accpar2, ACCParallelDirective)
    assert accpar2._default_present is False

    # Call __eq__
    eq_result = accpar == accpar2
    assert eq_result is False

    # But only with boolean values
    with pytest.raises(TypeError) as err:
        _ = ACCParallelDirective(default_present=3)
    assert ("The ACCParallelDirective default_present property must be a "
            "boolean but value '3' has been given." in str(err.value))

    # The default present value has getter and setter
    accpar2.default_present = True
    assert accpar2.default_present is True

    with pytest.raises(TypeError) as err:
        accpar2.default_present = "invalid"
    assert ("The ACCParallelDirective default_present property must be a "
            "boolean but value 'invalid' has been given." in str(err.value))

    # The begin string depends on the default present value
    accpar2.default_present = True
    assert accpar2.begin_string() == "acc parallel default(present)"
    accpar2.default_present = False
    assert accpar2.begin_string() == "acc parallel"

    # It has an end_string
    assert accpar2.end_string() == "acc end parallel"


def test_acc_atomics_is_valid_atomic_statement(fortran_reader):
    ''' Test the ACCAtomicDirective can identify when a statement is a valid
    expression to support OpenACC atomics. '''

    code = '''
    subroutine my_subroutine()
        integer, dimension(10, 10) :: A = 1
        integer, dimension(10, 10) :: B = 2
        integer :: i, j, val

        A(1,1) = A(1,1) * 2
        A(1,1) = A(1,1) / (2 + 3 - 5)
        A(1,1) = MAX(A(1,1), A(1,2))
    end subroutine
    '''
    tree = fortran_reader.psyir_from_source(code)
    for stmt in tree.walk(Assignment):
        assert ACCAtomicDirective.is_valid_atomic_statement(stmt)

    code = '''
    subroutine my_subroutine()
        integer, dimension(10, 10) :: A = 1
        integer, dimension(10, 10) :: B = 2
        integer :: i, j, val

        A(1,1) = A(1,1) ** 2  ! Operator is not supported
        A(:,1) = A(:,1) / 2      ! It is not a scalar expression
        A(1,1) = MOD(A(1,1), 3)  ! Intrinsic is not supported
    end subroutine
    '''
    tree = fortran_reader.psyir_from_source(code)
    for stmt in tree.walk(Assignment):
        assert not ACCAtomicDirective.is_valid_atomic_statement(stmt)

    # Its also not valid if its not an Assignment
    assert not ACCAtomicDirective.is_valid_atomic_statement(Return())


def test_acc_atomics_validate_global_constraints(fortran_reader, monkeypatch):
    ''' Test the ACCAtomicDirective can check the globals constraints to
    validate that the directive is correctly formed.'''

    code = '''
    subroutine my_subroutine()
        integer, dimension(10, 10) :: A = 1
        integer, dimension(10, 10) :: B = 2
        integer :: i, j, val

        A(1,1) = A(1,1) * 2
    end subroutine
    '''
    tree = fortran_reader.psyir_from_source(code)
    routine = tree.walk(Routine)[0]
    stmt = routine.children[0]
    atomic = ACCAtomicDirective()
    atomic.dir_body.addchild(stmt.detach())
    routine.addchild(atomic)

    # This is a valid atomic
    atomic.validate_global_constraints()

    # If the statement is invalid (for any reason already tested in a previous
    # test), it raises an error
    monkeypatch.setattr(atomic, "is_valid_atomic_statement", lambda _: False)
    with pytest.raises(GenerationError) as err:
        atomic.validate_global_constraints()
    assert "is not a valid OpenACC Atomic statement." in str(err.value)

    # If it doesn not have an associated statement
    atomic.dir_body[0].detach()
    with pytest.raises(GenerationError) as err:
        atomic.validate_global_constraints()
    assert ("Atomic directives must always have one and only one associated "
            "statement, but found " in str(err.value))


def test_acc_atomics_strings():
    ''' Test the ACCAtomicDirective begin and end strings '''
    atomic = ACCAtomicDirective()
    assert atomic.begin_string() == "acc atomic"
    assert atomic.end_string() == "acc end atomic"
