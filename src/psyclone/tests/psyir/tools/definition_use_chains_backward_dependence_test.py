# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2024-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------
'''This module contains the tests for the DefinitionUseChain class's
backward_accesses routine.'''

import pytest

from psyclone.psyir.nodes import (
    Assignment,
    Call,
    CodeBlock,
    IfBlock,
    Loop,
    Reference,
    Routine,
    WhileLoop,
)
from psyclone.psyir.symbols.datatypes import UnsupportedType
from psyclone.psyir.tools.definition_use_chains import DefinitionUseChain
from psyclone.psyir.transformations import ProfileTrans


def test_definition_use_chain_compute_backward_uses(fortran_reader):
    """ Test the _compute_backward_uses functionality."""

    # First test is a simple Reference with a following read.
    code = """
    subroutine x()
    integer :: a, b
    a = a + 1
    b = a
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    a_3 = psyir.walk(Reference)[3]
    # Check this is the lhs of the assignment
    assert a_3 is psyir.walk(Assignment)[1].rhs
    a_sig = a_3.get_signature_and_indices()[0]
    duc = DefinitionUseChain(
        a_3, control_flow_region=[routine]
    )
    basic_block_list = routine.children[:]
    # Need to set the start point and stop points similar to what
    # backward_accesses would do
    duc._start_point = routine.children[0].abs_position
    duc._stop_point = a_3.abs_position-1
    duc._compute_backward_uses(basic_block_list)
    assert len(duc.defsout[a_sig]) == 1
    # The lhs of a = a + 1
    assert duc.defsout[a_sig][0] is psyir.walk(Reference)[0]

    # Next we test a Reference with a write then a read - we should only get
    # the write, which should be in uses and defsout.
    code = """
    subroutine x()
    integer :: a, b, c
    c = a
    a = 2
    b = a
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    a_3 = psyir.walk(Reference)[4]
    a_sig = a_3.get_signature_and_indices()[0]
    duc = DefinitionUseChain(
        a_3, control_flow_region=[routine]
    )
    basic_block_list = routine.children[:]
    # Need to set the start point and stop points similar to what
    # backward_accesses would do
    duc._start_point = routine.children[0].abs_position
    duc._stop_point = a_3.abs_position - 1
    duc._compute_backward_uses(basic_block_list)
    assert len(duc.uses[a_sig]) == 0
    assert len(duc.defsout[a_sig]) == 1
    assert len(duc.killed[a_sig]) == 0
    # The lhs of a = 2
    assert duc.defsout[a_sig][0] is psyir.walk(Reference)[2]


def test_definition_use_chain_find_backward_accesses_basic_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the basic functionality of the routine."""

    code = """
subroutine foo(a, b)
real, intent(inout) :: a
real, intent(inout) :: b
real :: c, d, e, f
c = a + 1.0
e = a**2
f = cos(e)
c = d * a
d = c + 2.0
b = c + d
call bar(c, b)
b = b + c
e = a**3
a = 2
end subroutine foo
subroutine bar(x, y)
real, intent(in) :: x
real, intent(inout) :: y
x = x + 1.0
y = exp(x**2)
end subroutine bar
"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Creating use chain for the a in a = 2
    ref = routine.walk(Assignment)[8].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(
        ref, [routine]
    )
    reaches = chains.find_backward_accesses()[a_sig]
    # We find 2 results
    # the a in e = a**3
    # The call bar(c, b) as a isn't local and we can't guarantee its behaviour.
    assert len(reaches) == 2
    assert reaches[0] is routine.walk(Assignment)[7].rhs.children[0]
    assert reaches[1] is routine.walk(Call)[1]

    # Create use chain for c in b = c + d
    ref = routine.walk(Assignment)[5].rhs.children[0]
    c_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref, [routine])
    reaches = chains.find_backward_accesses()[c_sig]
    # We should find 2 results
    # C = d * a
    # d = C + 2.0
    assert reaches[0] is routine.walk(Assignment)[4].rhs.children[0]
    assert reaches[1] is routine.walk(Assignment)[3].lhs
    assert len(reaches) == 2


def test_definition_use_chain_find_backward_accesses_assignment(
    fortran_reader,
):

    code = """
    subroutine x()
    integer :: a
    a = 1
    a = a * a
    end subroutine
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start chain from A = a * a
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # We should find 3 results, both 3 references in
    # a = A * A
    # and A = 1
    assert len(reaches) == 3
    assert reaches[0] is routine.walk(Assignment)[1].rhs.children[1]
    assert reaches[1] is routine.walk(Assignment)[1].rhs.children[0]
    assert reaches[2] is routine.walk(Assignment)[0].lhs


def test_definition_use_chain_find_backward_accesses_ifelse_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour when there is an if/else block."""

    code = """
    subroutine x()
    integer :: a, b, c, d, e, f
    a = 1
    b = a + c
    if ( d > e) then
        a = 3
    else
        a = 4
    end if
    b = a + d
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from b = A + d.
    ref = routine.walk(Assignment)[4].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # TODO #2760 For now the if statement doesn't kill the accesses,
    # even though it will always be written to.
    assert len(reaches) == 4
    assert reaches[0] is routine.walk(Assignment)[3].lhs
    assert reaches[1] is routine.walk(Assignment)[2].lhs
    assert reaches[2] is routine.walk(Assignment)[1].rhs.children[0]
    assert reaches[3] is routine.walk(Assignment)[0].lhs

    # Also check that a = 4 backward access is not a = 3.
    a_3 = routine.walk(Assignment)[2].lhs
    a_4 = routine.walk(Assignment)[3].lhs
    a_sig = a_4.get_signature_and_indices()[0]
    chains = DefinitionUseChain([a_4])
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 2
    assert reaches[0] is not a_3
    assert reaches[1] is not a_3


def test_definition_use_chain_find_backward_accesses_psy_data_node_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour is as expected when the analysed code is inside
    a PSyDataNode (e.g. a ProfileNode), which is that it has to ignore
    this ancestor enclosing node."""

    # Just repeat the previous test but adding a ProfileNode on top
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f
    a = 1
    b = a + c
    if ( d > e) then
        a = 3
    else
        a = 4
    end if
    b = a + d
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    p_trans = ProfileTrans()
    # Skipping the first assignment is needed to improve the test coverage
    # because it needs to deal with the current_block
    p_trans.apply(routine[1:])
    # Start the chain from b = A + d.
    ref = routine.walk(Assignment)[4].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # Inside the ProfileRegion the DUC has to work as before, the 'a' has
    # 4 backwards accesses as shown in the previous test.
    assert len(reaches) == 4


def test_definition_use_chain_find_backward_accesses_loop_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour when there is a loop."""
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i

    a = 1
    do i = 1, 100
       a = a + i
       b = a + 2
    end do
    c = a + b
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from A = a + i.
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # We should have 4 reaches
    # First a = A + i
    # At this point it looks backwards in the same loop body before
    # considering more accesses outside of the loop.
    # Second is b = A + 2
    # Third is A = a + i
    # Finally it checks the statements outside control flow before the loop.
    # Last is A = 1
    assert len(reaches) == 4
    assert (
        reaches[0] is routine.walk(Assignment)[1].rhs.children[0]
    )
    assert (
        reaches[1] is routine.walk(Assignment)[2].rhs.children[0]
    )
    assert (
        reaches[2] is routine.walk(Assignment)[1].lhs
    )
    assert reaches[3] is routine.walk(Assignment)[0].lhs

    # Check if we access a loop variable
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i

    i = 2
    do i = 1, 100
       a = a + i
       b = a + 2
    end do
    i = 1231
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from I = 1231.
    ref = routine.walk(Assignment)[3].lhs
    i_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[i_sig]
    # We should have 2 reaches
    # It should be the the i in the loop and then the loop variable, which
    # kills the chain as loop variables are guaranteed writes.
    assert len(reaches) == 2
    assert reaches[0] is routine.walk(Assignment)[1].rhs.children[1]
    assert reaches[1] is routine.walk(Loop)[0].variable_reference


def test_definition_use_chain_find_backward_accesses_while_loop_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour when there is a while loop."""
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i
    i = 100
    a = 1
    do while (a < i)
        a = a + 3
    end do
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from A = a + 3.
    ref = routine.children[2].loop_body.children[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]

    assert len(reaches) == 4
    assert reaches[0] is routine.walk(WhileLoop)[0].condition.children[0]
    assert reaches[1] is routine.walk(Assignment)[2].lhs
    assert (
        reaches[2] is routine.walk(Assignment)[2].rhs.children[0]
    )
    assert reaches[3] is routine.walk(Assignment)[1].lhs


def test_definition_use_chain_backward_accesses_nested_loop_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour when there is a nested loop."""
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i
    i = 100
    a = 1
    do while(a < i)
       a = a + 3
       do while(b < 5 * i)
          b = b + a
       end do
    end do
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from b = b + A.
    loops = routine.walk(WhileLoop)
    ref = loops[1].walk(Assignment)[0].rhs.children[1]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # TODO #2760 The backwards accesses should not continue past a = a + 3 as
    # to reach the b = b + a statement we must have passed through the
    # a = a + 3 statement.
    # Results should be b = b + A, A = A + 3 and the a < i condition
    # then the A = 1
    assert len(reaches) == 4
    assert reaches[0] is loops[0].condition.children[0]
    assert reaches[1] is loops[1].walk(Assignment)[0].rhs.children[1]
    assert reaches[2] is loops[0].walk(Assignment)[0].lhs
    assert reaches[3] is routine.walk(Assignment)[1].lhs


def test_definition_use_chain_find_backward_accesses_structure_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour when a structureReference is provided."""
    code = """
    subroutine x()
    use some_mod
    a%b = 1
    a%c = 2
    a%b = 3
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[2].lhs
    sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Assignment)[0].lhs


def test_definition_use_chain_find_backward_accesses_no_control_flow_example(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour for a simple case with no control flow with
    an assignment."""
    code = """
    subroutine x()
    integer :: a
    a = a + 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Assignment)[0].rhs.children[0]


def test_definition_use_chain_find_backward_accesses_codeblock(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour for a simple case with a CodeBlock."""
    code = """
    subroutine x()
    integer :: a
    a = a + 2
    print *, a
    a = 3
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # We consider CodeBlocks as guaranteed write (even if in this case it
    # is not), so the backwards only reaches to the print statement
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(CodeBlock)[0].children[0]


def test_definition_use_chain_find_backward_accesses_codeblock_and_call_nlocal(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour for a simple case with a CodeBlock and a Call, and
    where the variable is not a local variable."""
    code = """
    subroutine x()
    use some_mod
    print *, a
    call b(a)
    a = a + 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 1
    # Result is the argument of the call
    assert reaches[0] is routine.walk(Call)[0].children[1]


def test_definition_use_chain_find_backward_accesses_codeblock_and_call_cflow(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour for a simple case with a CodeBlock and a Call inside
    control flow, and where the variable is not a local variable."""
    code = """
    subroutine x()
    use some_mod
    call c()
    if(cond) then
      print *, a
      call b(a)
    end if
    a = a + 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 2
    assert reaches[0] is routine.walk(Call)[1].children[1]
    assert reaches[1] is routine.walk(Call)[0]


def test_definition_use_chain_find_backward_accesses_codeblock_and_call_local(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour for a simple case with a CodeBlock and a Call, and
    where the variable is a local variable."""
    code = """
    subroutine x()
    use some_mod
    integer :: a
    call b(a)
    print *, a
    a = a + 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(CodeBlock)[0].children[0]


def test_definition_use_chain_find_backward_accesses_call_and_codeblock_nlocal(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour for a simple case with a Call then a Codeblock, and
    where the variable is not a local variable."""
    code = """
    subroutine x()
    use some_mod
    print *, a
    call b()
    a = 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Call)[0]


def test_definition_use_chains_goto_statement(
    fortran_reader,
):
    """Tests that we get an error when a region contains a GOTO statement."""
    code = """
    subroutine x()
    integer :: a
    print *, a
    GOTO 100
    100 a = a + 3
    a = 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    chains = DefinitionUseChain([routine.walk(Assignment)[0].lhs])
    with pytest.raises(NotImplementedError) as excinfo:
        chains.find_backward_accesses()
    assert ("DefinitionUseChains can't handle code containing GOTO statements"
            in str(excinfo.value))


def test_definition_use_chains_exit_statement(
    fortran_reader,
):
    """Check that DefinitionUseChains ignore statements after an exit statement
    in a loop."""
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i

    a = 1
    do i = 1, 100
       a = a + i
       print *, a
       exit
       b = a + 2
    end do
    c = a + b
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from a = A +i.
    ref = routine.walk(Assignment)[1].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # We should have 2 reaches
    # First is A = a + i
    # Second is A = 1
    assert len(reaches) == 2
    assert reaches[0] is routine.walk(Assignment)[1].lhs
    assert reaches[1] is routine.walk(Assignment)[0].lhs
    pytest.xfail(reason="Issue #2760: DefinitionUseChains should not search "
                        "again in a loop when there is a guaranteed exit "
                        "statement")


def test_definition_use_chains_cycle_statement(
    fortran_reader,
):
    """Check that DefinitionUseChains ignore statements after a return
    statement in a loop."""
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i

    a = 1
    do i = 1, 100
       a = a + i
       a = b * 4
       cycle
       b = a + 2
    end do
    c = a + b
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from a = A +i.
    ref = routine.walk(Assignment)[1].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # We should have 2 reaches
    # A = b * 4
    # A = 1
    assert len(reaches) == 2
    assert reaches[0] is routine.walk(Assignment)[2].lhs
    assert reaches[1] is routine.walk(Assignment)[0].lhs


def test_definition_use_chains_return_statement(
    fortran_reader,
):
    """Check that DefinitionUseChains ignore statements after a cycle statement
    in a loop."""
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i

    a = 1
    do i = 1, 100
       a = a + i
       a = b + 4
       return
       b = a + 2
    end do
    c = a + b
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from a = A +i.
    ref = routine.walk(Assignment)[1].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # We should have 2 reaches
    # A = b * 4
    # A = 1
    assert len(reaches) == 2
    assert reaches[0] is routine.walk(Assignment)[2].lhs
    assert reaches[1] is routine.walk(Assignment)[0].lhs


def test_definition_use_chains_backward_accesses_multiple_routines(
    fortran_reader,
):
    '''Test the backward_accesses function doesn't find accesses outside of the
    containing subroutine.'''
    code = """
module my_mod
    integer :: a, b
    contains
    subroutine test()
         a = 1
    end subroutine
    subroutine test2()
        b = a
    end subroutine
end module
"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[1]
    ref = routine.walk(Assignment)[0].rhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 0


def test_definition_use_chains_backward_accesses_nonassign_reference_in_loop(
    fortran_reader,
):
    '''Coverage completion to handle the case where the passed reference is
    not part of an assignment and within a loop.'''
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i

    a = 1
    do i = 1, 100
       a = a + i
       call p(a)
       return
       b = a + 2
    end do
    c = a + b
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Call)[0].children[1]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    # TODO #2760 The backwards accesses should not continue past a = a + i
    # when searching backwards in the loop, or to a = 1
    assert len(reaches) == 3
    assert reaches[0] is routine.walk(Assignment)[1].lhs
    assert reaches[1] is routine.walk(Call)[0].children[1]
    assert reaches[2] is routine.walk(Assignment)[0].lhs


def test_definition_use_chains_backward_accesses_empty_schedules(
    fortran_reader,
):
    '''Test the case where we have empty schedules inside
    various type of code.'''
    code = """
    subroutine x()
    integer :: a, i
    a = 1
    do i = 1, 100
    end do
    if(.TRUE.) then
    else
    endif
    do while(.FALSE.)
    end do
    a = a + a
    end subroutine x
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 3
    assert reaches[0] is routine.walk(Assignment)[1].rhs.children[1]
    assert reaches[1] is routine.walk(Assignment)[1].rhs.children[0]
    assert reaches[2] is routine.walk(Assignment)[0].lhs


def test_definition_use_chains_backward_accesses_inquiry_func(
    fortran_reader,
):
    '''Test the case where we have an inquiry function
    accessing the symbol of interest.'''
    code = """
    subroutine x()
    use some_mod, only: func
    integer, dimension(100) :: a
    integer :: b

    b = func(lbound(a))
    a = 1
    end subroutine
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 0


def test_definition_use_chain_find_backward_accesses_pure_call(
    fortran_reader,
):
    """Functionality test for the find_backward_accesses routine. This
    tests the behaviour for a pure subroutine call."""
    code = """
    pure subroutine y(in)
        integer :: in
        in = in + 1
    end subroutine y

    subroutine x(a, b)
    integer :: a, b
    a = 2
    call y(b)
    a = a + 2
    b = 1
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[1]
    # Find the a in the rhs of the second assignment
    assign2 = routine.walk(Assignment)[1]
    rhs_a = assign2.rhs.children[0]
    a_sig = rhs_a.get_signature_and_indices()[0]
    chains = DefinitionUseChain([rhs_a])
    reaches = chains.find_backward_accesses()[a_sig]
    assert len(reaches) == 1
    # Result is lhs of the first assignment
    lhs_assign1 = routine.walk(Assignment)[0].lhs
    assert reaches[0] is lhs_assign1

    # Get the lhs of the b = 1 assignment
    lhs_assign3 = routine.walk(Assignment)[2].lhs
    b_sig = lhs_assign3.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs_assign3])
    reaches = chains.find_backward_accesses()[b_sig]
    assert len(reaches) == 1
    # We should find the argument in the pure subroutine call
    assert reaches[0] is routine.walk(Call)[0].children[1]


def test_definition_use_chain_find_backward_accesses_ancestor_call(
    fortran_reader,
):
    """Test that we don't find an ancestor call for a Reference when
    looking for its backward accesses."""
    code = """
    subroutine foo(a, b)
    real, intent(inout) :: a
    real, intent(inout) :: b
    real :: c, d, e, f

    c = d * a
    b = c + d
    call bar(c, b)
    b = b + c
    end subroutine foo
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.find_routine_psyir("foo")
    call = psyir.walk(Call)[0]
    arg = call.arguments[1]
    b_sig = arg.get_signature_and_indices()[0]
    chain = DefinitionUseChain([arg])
    all_prev = chain.find_backward_accesses()[b_sig]
    # Check that the ancestor call of b isn't a backward access.
    assert not isinstance(all_prev[0], Call)
    # The correct previous access should be the Reference to b in
    # b = c + d.
    assert all_prev[0] is routine.children[1].lhs


def test_backward_accesses_nested_loop(fortran_reader):
    """Test that if we have many nested loops we don't repeat the same
    reference in the result."""
    code = """subroutine x
    integer :: i, j, k, l

    do i = 1, 100
      do j = 1, 100
        do k = 1, 100
          l = 1
        end do
      end do
    end do
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    lhs = psyir.walk(Assignment)[0].lhs
    l_sig = lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs])
    reaches = chains.find_backward_accesses()[l_sig]
    assert len(reaches) == 1


def test_backward_accesses_unsupported_type_simple_assignment(fortran_reader):
    """Test that if we have an unsupported type we get the expected
    worst-case behaviour from the DUCs."""
    # Test the result for assignments
    code = """
    subroutine x
    integer, pointer :: c
    integer, target :: b

    c = 1
    b = c
    b = 1
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    assign = psyir.walk(Assignment)[-1]
    b_sig = assign.lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.lhs)
    reaches = chains.find_backward_accesses()[b_sig]
    # Check the datatypes of the input and output are as expected.
    assert isinstance(assign.lhs.datatype, UnsupportedType)
    assert isinstance(psyir.walk(Assignment)[1].lhs.datatype,
                      UnsupportedType)
    # The result should be the access to b in the b = c
    # assignment.
    assert len(reaches) == 1
    assert reaches[0] is psyir.walk(Assignment)[1].lhs


def test_backward_accesses_unsupported_type_assignment_lhs(fortran_reader):
    """Test that for an unsupported type on the lhs of an assignment it
    correctly points to unsupported types on the rhs of the same assignment.
    """
    code = """
    subroutine x
    integer, target :: a
    integer, pointer :: c
    integer :: b

    c = 1
    b = c
    a = 1
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    assigns = psyir.walk(Assignment)
    assign = assigns[-1]
    a_sig = assign.lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.lhs)
    reaches = chains.find_backward_accesses()[a_sig]

    # Check the datatypes of the input and outputs are as expected.
    assert isinstance(assign.lhs.datatype, UnsupportedType)
    assert isinstance(assigns[1].rhs.datatype, UnsupportedType)
    assert isinstance(assigns[0].lhs.datatype, UnsupportedType)

    # The result should be the two accesses to c in b = C
    # and C = 1 (as C is an UnsupportedType).
    assert len(reaches) == 2
    assert reaches[0] is assigns[1].rhs
    assert reaches[1] is assigns[0].lhs


def test_backward_accesses_unsupported_type_assignment_rhs(fortran_reader):
    """Test that for an unsupported type on the rhs of an assignment the
    backward search doesn't point to the lhs of the same assignment."""
    # Test that we don't get the lhs of the assignment when
    # searching backwards from an UnsupportedType on the rhs
    # of the assignment.
    code = """
    subroutine test
    integer :: a
    integer, pointer :: b, c

    b = 1
    c = 2
    a = b + c
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    assigns = psyir.walk(Assignment)
    assign = assigns[-1]
    # Start from a = b + C.
    c_sig = assign.rhs.children[1].get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.rhs.children[1])
    reaches = chains.find_backward_accesses()[c_sig]

    # Check the datatype of the input and outputs are as expected.
    assert isinstance(assign.rhs.children[1].datatype, UnsupportedType)
    assert isinstance(assign.rhs.children[0].datatype, UnsupportedType)

    # The result should be a = B + c and C = 2 (both b and c are
    # UnsupportedTypes so could reference the same memory, therefore the
    # DefinitionUseChains treats them as the same variable).
    assert len(reaches) == 2
    assert reaches[0] is assigns[2].rhs.children[0]
    assert reaches[1] is assigns[1].lhs


def test_backward_accesses_supported_unsupported_assignments(fortran_reader):
    """Test that we don't add an UnsupportedType on the lhs of an assignment
    for a supported datatype"""
    code = """subroutine test
    integer :: a
    integer, pointer :: b

    b = 1
    b = a
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    assign = psyir.walk(Assignment)[-1]
    a_sig = assign.rhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.rhs)
    reaches = chains.find_backward_accesses()[a_sig]
    # Check the datatypes are as expected
    assert not isinstance(assign.rhs, UnsupportedType)
    assert isinstance(psyir.walk(Assignment)[0].lhs.datatype,
                      UnsupportedType)
    # Supported datatypes cannot be referenced by UnsupportedType
    # nodes.
    assert len(reaches) == 0

    # Check that the known type Reference a doesn't hit
    # the unsupported types on the rhs of assignments.
    code = """subroutine test
    integer :: a, d
    integer, pointer :: b
    integer, pointer :: c

    d = c
    b = a
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    assigns = psyir.walk(Assignment)
    assign = assigns[-1]
    a_sig = assign.rhs.get_signature_and_indices()[0]
    b_sig = assign.lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([assign.rhs, assign.lhs])
    reaches = chains.find_backward_accesses()
    # Check the datatypes
    assert not isinstance(assign.rhs.datatype, UnsupportedType)
    assert isinstance(assign.lhs.datatype, UnsupportedType)
    assert isinstance(assigns[0].rhs.datatype, UnsupportedType)
    assert len(reaches[a_sig]) == 0
    # b and c could be aliased as both are UnsupportedTypes.
    assert len(reaches[b_sig]) == 1
    assert reaches[b_sig][0] is assigns[0].rhs


def test_backward_accesses_unsupported_type_lhs_ends_chain(fortran_reader):
    """Test that if the lhs of a found assignment is an UnsupportedType
    then we skip any UnsupportedTypes on the rhs"""
    code = """subroutine test

    integer, pointer :: b, a

    a = b
    a = 1
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    assigns = psyir.walk(Assignment)
    assign = assigns[-1]
    a_sig = assign.lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.lhs)
    reaches = chains.find_backward_accesses()[a_sig]
    assert isinstance(assign.lhs.datatype, UnsupportedType)
    assert isinstance(assigns[0].lhs.datatype, UnsupportedType)
    assert isinstance(assigns[0].rhs.datatype, UnsupportedType)
    assert len(reaches) == 1
    assert reaches[0] is assigns[0].lhs


def test_backward_accesses_unsupported_type_puresub_arguments(fortran_reader):
    """Test that unsupported type arguments to pure subroutines are always
    counted as an access. The DUCs consider all UnsupportedType accesses
    as the same variable for computing accesses."""
    code = """
    pure subroutine test(a)
        integer :: a
        a = a * 2
    end subroutine test
    subroutine test2
        integer :: a
        integer, pointer :: b
        integer, target :: c
        a = 1
        call test(b)
        c = 2
    end subroutine test2"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[1]
    assigns = routine.walk(Assignment)
    assign = assigns[-1]
    c_sig = assign.lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.lhs)
    reaches = chains.find_backward_accesses()[c_sig]

    # Check the datatypes
    assert isinstance(assign.lhs.datatype, UnsupportedType)
    assert isinstance(routine.walk(Call)[0].arguments[0].datatype,
                      UnsupportedType)
    # The result should be the b argument to call test(b)
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Call)[0].arguments[0]


def test_backward_accesses_unsupported_if_condition(fortran_reader):
    """Test that unsupported type references in non assignment non-Call
    locations are counted as a read to all unsupported type references."""
    code = """subroutine test
    integer, pointer :: a
    logical, pointer :: b
    integer :: c

    a = 1
    if (b) then
    end if
    a = c
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    assign = psyir.walk(Assignment)[-1]
    a_sig = assign.lhs.get_signature_and_indices()[0]
    c_sig = assign.rhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.children)
    reaches = chains.find_backward_accesses()

    # Check the datatypes
    assert isinstance(assign.lhs.datatype, UnsupportedType)
    assert not isinstance(assign.rhs.datatype, UnsupportedType)
    assert isinstance(psyir.walk(IfBlock)[0].condition.datatype,
                      UnsupportedType)
    assert isinstance(psyir.walk(Assignment)[0].lhs.datatype,
                      UnsupportedType)

    # The result should be the access to b in the if condition and the
    # previous access to a as both are UnsupportedTypes.
    assert len(reaches[a_sig]) == 2
    assert reaches[a_sig][0] is psyir.walk(IfBlock)[0].condition
    assert reaches[a_sig][1] is psyir.walk(Assignment)[0].lhs
    assert len(reaches[c_sig]) == 0


def test_backward_access_unsupported_ref_in_codeblock(fortran_reader):
    """Test that unsupported type references in CodeBlocks are hit for
    UnsupportedType inputs."""
    code = """subroutine test
    integer, pointer :: a, b
    print *, b
    a = 1
    print *, b
    a = 2
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    assign = psyir.walk(Assignment)[-1]
    a_sig = assign.lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.lhs)
    reaches = chains.find_backward_accesses()[a_sig]
    # Check datatypes
    assert isinstance(assign.lhs.datatype, UnsupportedType)

    assert len(reaches) == 1
    assert reaches[0] is psyir.walk(CodeBlock)[1].children[0]


def test_backward_accesses_unsupported_lhs_in_loop(fortran_reader):
    """ Test that if we are in a loop we see the lhs of an assignment
    correctly when its an UnsupportedType."""
    code = """subroutine test
    integer :: i
    integer, target :: a
    integer, target :: b

    do i = 1, 100
        a = b * 2
    end do
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    assign = psyir.walk(Assignment)[-1]
    b_sig = assign.rhs.children[0].get_signature_and_indices()[0]
    chains = DefinitionUseChain(assign.rhs.children[0])
    reaches = chains.find_backward_accesses()[b_sig]
    # Check datatypes
    assert isinstance(assign.rhs.children[0].datatype, UnsupportedType)
    assert isinstance(assign.lhs.datatype, UnsupportedType)
    assert len(reaches) == 1
    assert reaches[0] is assign.lhs


def test_backward_accesses_unsupportedtype_pure_call_argument(fortran_reader):
    """Test that if we have a pure call argument that is an UnsupportedType it
    is found for UnsupportedType and not for supported types."""
    code = """
    pure subroutine x(b)
        integer, target :: b
        b = 1
    end subroutine
    subroutine test
    integer :: i
    integer, target :: a
    integer, target :: b

    call x(b) !2 copies to test only the closest is found.
    call x(b)
    i = a + i
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[1]
    assign = routine.walk(Assignment)[-1]
    a_sig = assign.rhs.children[0].get_signature_and_indices()[0]
    i_sig = assign.rhs.children[1].get_signature_and_indices()[0]
    chains = DefinitionUseChain([assign.rhs.children[0],
                                 assign.rhs.children[1]])
    reaches = chains.find_backward_accesses()

    # Check datatypes
    assert isinstance(assign.rhs.children[0].datatype, UnsupportedType)
    assert not isinstance(assign.rhs.children[1].datatype, UnsupportedType)
    assert isinstance(routine.walk(Call)[1].arguments[0].datatype,
                      UnsupportedType)

    assert len(reaches[a_sig]) == 1
    assert reaches[a_sig][0] is routine.walk(Call)[1].arguments[0]
    assert len(reaches[i_sig]) == 0


def test_backward_accesses_select_type(fortran_reader):
    '''Test that dependencies pass through a select type node as
    PSyclone doesn't know which code might be accessed.'''
    code = """subroutine test(a)
    class(*), allocatable :: a

    integer :: i

    i = 1
    select type(a)
        type is(integer)
           i = 2
        type is(real)
           i = 3
    end select
    i = 4
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    references = psyir.walk(Reference)

    # Test for i = 4 lhs. Should have 3 prev accesses to all of the
    # previous accesses to i
    prev_accesses = references[4].previous_accesses()

    assert len(prev_accesses) == 3
    # The second reference in the list is a, the rest are the is in order.
    assert prev_accesses[0] is references[3]
    assert prev_accesses[1] is references[2]
    assert prev_accesses[2] is references[0]

    # Test for i = 3 lhs. Should only have one prev access to
    # the i = 1.
    prev_accesses = references[3].previous_accesses()
    assert len(prev_accesses) == 1
    assert prev_accesses[0] is references[0]


def test_backward_accesses_select_type_inside_loop(fortran_reader):
    '''Test that dependencies for nodes inside a select type node inside
    a loop can find any of the containing references.'''
    code = """subroutine test(a)
    class(*), allocatable :: a

    integer :: i, loop

    i = 1
    do loop = 1, 100
        select type(a)
            type is(integer)
               i = 2
            type is(real)
               i = 3
        end select
    end do
    i = 4
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    references = psyir.walk(Reference)

    # Test for i = 4 lhs. Should have 3 prev accesses to all of the
    # previous accesses to i, unchanged as to when there is no loop.
    previous_accesses = references[5].previous_accesses()

    assert len(previous_accesses) == 3
    assert previous_accesses[0] is references[4]
    assert previous_accesses[1] is references[3]
    assert previous_accesses[2] is references[0]

    # Test for i = 2 lhs. Should have prev accesses to any of the references
    # inside the select type and i = 1.
    previous_accesses = references[3].previous_accesses()
    assert len(previous_accesses) == 3
    assert previous_accesses[0] is references[4]
    assert previous_accesses[1] is references[3]
    assert previous_accesses[2] is references[0]


def test_backward_access_loop_var(fortran_reader):
    ''' Test that the DUCs find a loop variable when searching
    for backward_accesses.'''
    psyir = fortran_reader.psyir_from_source("""
        subroutine test
        integer :: a, i

        i = a
        do i = 1, 100

        end do
        i = 1
        end subroutine
        """)
    routine = psyir.walk(Routine)[0]
    lhs = routine.walk(Assignment)[1].lhs
    l_sig = lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs])
    reaches = chains.find_backward_accesses()[l_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Loop)[0].variable_reference


def test_backward_access_loop_in_ifblock(fortran_reader):
    ''' Test that the DUCS find previous accesses inside the asme loop
    when a loop is contained within an ifblock.'''
    psyir = fortran_reader.psyir_from_source("""
    subroutine test
    integer :: a, i, b

    a = 0
    if (a > 3) then
        b = 1
        do i = 1, 2
           b = a
           a = 1
        enddo
    end if

    end subroutine test""")
    assigns = psyir.walk(Assignment)
    ifblock = psyir.walk(IfBlock)[0]
    rhs = assigns[2].rhs
    a_sig = rhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([rhs])
    reaches = chains.find_backward_accesses()[a_sig]

    # The results are A = 1, A > 3 and A = 0. There is no self result
    # as any backwards access in the loop will hit the guaranteed write of
    # A = 1.
    assert len(reaches) == 3
    assert reaches[0] is assigns[3].lhs
    assert reaches[1] is ifblock.condition.children[0]
    assert reaches[2] is assigns[0].lhs


def test_backward_access_call_argument_in_assignment(fortran_reader):
    ''' Test that the backward accesses works correctly when we start at
    the argument of a call inside an assignment.'''
    psyir = fortran_reader.psyir_from_source("""
    subroutine test
    use some_mod
    integer :: a

    a = 1
    a = func(a)
    end subroutine test""")
    assigns = psyir.walk(Assignment)
    rhs_a = assigns[1].rhs.children[1]
    a_sig = rhs_a.get_signature_and_indices()[0]
    chains = DefinitionUseChain([rhs_a])
    reaches = chains.find_backward_accesses()[a_sig]

    assert len(reaches) == 1
    assert reaches[0] is assigns[0].lhs
    reaches = chains.find_backward_accesses
