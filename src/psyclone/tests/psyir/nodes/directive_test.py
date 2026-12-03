# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Performs py.test tests on the PSyIR Directive node. '''

import os
from collections import OrderedDict

import pytest

from psyclone.core import AccessType, Signature, VariablesAccessMap
from psyclone.errors import GenerationError
from psyclone.gocean1p0 import GOKern
from psyclone.parse.algorithm import parse
from psyclone.psyGen import PSyFactory
from psyclone.psyir import nodes
from psyclone.psyir.symbols import ScalarType
from psyclone.tests.utilities import get_invoke
from psyclone.transformations import ACCDataTrans, LFRicOMPParallelLoopTrans

BASE_PATH = os.path.join(os.path.dirname(os.path.dirname(os.path.dirname(
    os.path.abspath(__file__)))), "test_files", "lfric")


def test_directive_backward_dependence():
    '''Test that the backward_dependence method works for Directives,
    returning the closest dependent Node before the current Node in
    the schedule or None if none are found.'''
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "15.14.1_multi_aX_plus_Y_builtin.f90"),
        api="lfric")
    psy = PSyFactory("lfric", distributed_memory=True).create(invoke_info)
    invoke = psy.invokes.invoke_list[0]
    schedule = invoke.schedule
    otrans = LFRicOMPParallelLoopTrans()
    for child in schedule.children:
        otrans.apply(child)
    # 1: omp directive no backwards dependence
    omp3 = schedule.children[2]
    assert not omp3.backward_dependence()
    # 2: omp to omp backward dependence
    # a) many steps
    last_omp_node = schedule.children[6]
    prev_dep_omp_node = schedule.children[3]
    assert last_omp_node.backward_dependence() == prev_dep_omp_node
    # b) previous
    assert prev_dep_omp_node.backward_dependence() == omp3
    # 3: globalsum dependencies
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "15.14.3_sum_setval_field_builtin.f90"),
        api="lfric")
    psy = PSyFactory("lfric", distributed_memory=True).create(invoke_info)
    invoke = psy.invokes.invoke_list[0]
    schedule = invoke.schedule
    otrans.apply(schedule.children[0])
    otrans.apply(schedule.children[1])
    otrans.apply(schedule.children[3])
    omp1 = schedule.children[0]
    omp2 = schedule.children[1]
    global_sum = schedule.children[2]
    omp3 = schedule.children[3]
    # a) omp3 depends on global sum
    assert omp3.backward_dependence() == global_sum
    # b) global sum depends on omp2
    assert global_sum.backward_dependence() == omp2
    # c) omp2 (sum) depends on omp1
    assert omp2.backward_dependence() == omp1


def test_create_data_movement_deep_copy_refs(fortran_reader):
    '''Tests for the create_data_movement_deep_copy_refs() method. This method
    is responsible for creating the required list of References for deep-
    copying any given type of Reference over to a remote address space (in e.g.
    OpenACC or OpenMP).

    '''
    psyir = fortran_reader.psyir_from_source(
        '''
program my_prog
  use some_mod
  implicit None
  integer :: ji = 1
  real :: a_scalar = 0.5
  real :: a(10)
  type(my_type) :: b, d(5)
  a(:) = 10.0
  b%grid(ji)%data(:) = a(:) + a_scalar
  d(ji)%grid(2)%data(:) = 3.0
  a_scalar = 1.0
  a(:) = a(:) + 1.0
  call some_sub(d)
end program my_prog
''')
    sched = psyir.walk(nodes.Routine)[0]
    # Use the ACCDataTrans transformation to insert the directive to test.
    data_trans = ACCDataTrans()
    # Flat array.
    data_trans.apply(sched[0])
    reads, writes, readwrites = sched[0].create_data_movement_deep_copy_refs()
    assert all(isinstance(obj, OrderedDict) for obj in
               [reads, writes, readwrites])
    sig = Signature('a')
    assert isinstance(writes[sig], nodes.Reference)
    assert writes[sig].symbol.name == "a"
    # Structure access.
    data_trans.apply(sched[1])
    reads, writes, readwrites = sched[1].create_data_movement_deep_copy_refs()
    assert isinstance(reads[Signature("a")], nodes.Reference)
    assert Signature("a_scalar") not in reads
    assert isinstance(writes[Signature("b")], nodes.Reference)
    assert isinstance(writes[Signature(("b", "grid"))],
                      nodes.StructureReference)
    assert isinstance(writes[Signature(("b", "grid", "data"))],
                      nodes.StructureReference)
    # Array of structures access.
    data_trans.apply(sched[2])
    reads, writes, readwrites = sched[2].create_data_movement_deep_copy_refs()
    assert isinstance(writes[Signature("d")], nodes.Reference)
    assert isinstance(writes[Signature(("d", "grid"))],
                      nodes.StructureReference)
    assert isinstance(writes[Signature(("d", "grid", "data"))],
                      nodes.StructureReference)
    # Scalars are excluded.
    data_trans.apply(sched[3])
    reads, writes, readwrites = sched[3].create_data_movement_deep_copy_refs()
    assert not reads and not writes and not readwrites
    data_trans.apply(sched[4])
    # Statement that reads and writes a variable.
    reads, writes, readwrites = sched[4].create_data_movement_deep_copy_refs()
    assert not reads and not writes
    assert isinstance(readwrites[Signature("a")], nodes.Reference)
    # Subroutine call - the arg. is conservatively assumed to be read-write.
    data_trans.apply(sched[5])
    reads, writes, readwrites = sched[5].create_data_movement_deep_copy_refs()
    assert not writes
    assert not reads
    assert Signature("d") in readwrites


def test_create_data_movement_deep_copy_refs_missing_symbol(fortran_reader):
    '''Ignore accesses to module symbols when a routine is detached from its
    enclosing module, as happens temporarily when copying a tree.'''
    psyir = fortran_reader.psyir_from_source('''
module my_mod
  use some_mod, only: grid_type
  type(grid_type) :: grid
contains
  subroutine my_sub()
    real :: target(10)
    target(:) = grid%data(:)
  end subroutine my_sub
end module my_mod
''')
    routine = psyir.walk(nodes.Routine)[0]
    directive = nodes.RegionDirective(children=[routine.children[0].detach()])
    routine.addchild(directive)

    reads, writes, readwrites = directive.create_data_movement_deep_copy_refs()
    assert list(reads) == [Signature("grid"), Signature("grid%data")]
    assert list(writes) == [Signature("target")]
    assert not readwrites

    # The reference to grid remains, but its symbol is no longer in scope.
    # Local symbols must still be included in the data movement analysis.
    routine.detach()
    assert routine.symbol_table.lookup("grid", otherwise=None) is None
    reads, writes, readwrites = directive.create_data_movement_deep_copy_refs()
    assert not reads
    assert list(writes) == [Signature("target")]
    assert writes[Signature("target")].symbol is routine.symbol_table.lookup(
        "target")
    assert not readwrites


def test_regiondirective_children_validation():
    '''Test that children added to RegionDirective are validated.
        RegionDirective accepts 1 Schedule as child.

    '''
    directive = nodes.RegionDirective()
    datanode = nodes.Literal("1", ScalarType.integer_type())
    schedule = nodes.Schedule()

    # First child
    with pytest.raises(GenerationError) as excinfo:
        directive.children[0] = datanode
    assert ("Item 'Literal' can't be child 0 of 'RegionDirective'. The valid "
            "format is: 'Schedule'." in str(excinfo.value))

    # Additional children
    with pytest.raises(GenerationError) as excinfo:
        directive.addchild(schedule)
    assert ("Item 'Schedule' can't be child 1 of 'RegionDirective'. The valid "
            "format is: 'Schedule'." in str(excinfo.value))


def test_standalonedirective_children_validation():
    '''Test that children cannot be added to StandaloneDirective.'''
    cdir = nodes.StandaloneDirective()
    schedule = nodes.Schedule()

    # test adding child
    with pytest.raises(GenerationError) as excinfo:
        cdir.addchild(schedule)
    assert ("Item 'Schedule' can't be child 0 of 'StandaloneDirective'. The "
            "valid format is: 'Clause*'." in str(excinfo.value))


def test_directive_accesses():
    '''Test that the next_accesses and previous_accesses methods
    of Directive return an empty list.'''
    x = nodes.StandaloneDirective()
    assert x.next_accesses() == []
    assert x.previous_accesses() == []


def test_create_data_movement_deep_copy_refs_non_ref_node(monkeypatch):
    '''Test that create_data_movement_deep_copy_refs() uses the symbol looked
    up in the symbol table rather than assuming the access node has a
    `.symbol` attribute (e.g. GOKern or LFRicKern).'''
    # 1. Explicit test with GOKern as the recorded access node.
    _, invoke = get_invoke("single_invoke.f90", "gocean", idx=0)
    sched = invoke.schedule
    gokern = sched.walk(GOKern)[0]

    def fake_reference_accesses():
        vam = VariablesAccessMap()
        vam.add_access(Signature("cu_fld"), AccessType.READWRITE, gokern)
        return vam

    monkeypatch.setattr(gokern, "reference_accesses", fake_reference_accesses)
    ACCDataTrans().apply(sched.children)
    directive = sched.children[0]
    copy_syms = [
        ref.symbol for clause in directive.clauses
        for ref in clause.children if isinstance(ref, nodes.Reference)
    ]
    assert sched.symbol_table.lookup("cu_fld") in copy_syms

    # 2. End-to-end test with LFRicKern (which records itself as access node).
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "1_single_invoke.f90"), api="lfric")
    psy = PSyFactory("lfric", distributed_memory=False).create(invoke_info)
    lfric_sched = psy.invokes.invoke_list[0].schedule
    ACCDataTrans().apply(lfric_sched.children)
    lfric_dir = lfric_sched.children[0]
    lfric_syms = [
        ref.symbol.name for clause in lfric_dir.clauses
        for ref in clause.children if isinstance(ref, nodes.Reference)
    ]
    assert "f1_data" in lfric_syms
