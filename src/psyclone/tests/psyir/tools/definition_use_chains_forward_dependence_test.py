# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2024-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------
'''This module contains the tests for the DefinitionUseChain class's
forward_accesses routine.'''

import pytest

from psyclone.errors import InternalError
from psyclone.psyir.nodes import (
    ArrayReference,
    Assignment,
    Call,
    CodeBlock,
    IfBlock,
    Loop,
    Node,
    OMPParallelDirective,
    Reference,
    Routine,
    SelectType,
    TypeGuard,
    WhileLoop,
)
from psyclone.psyir.symbols import DataSymbol, ScalarType, UnsupportedType
from psyclone.psyir.tools.definition_use_chains import DefinitionUseChain
from psyclone.psyir.transformations import OMPParallelTrans


def test_definition_use_chain_init_and_properties(fortran_reader):
    """Test the initialisation of the DefinitionUseChain class."""
    code = """subroutine test(a)
    Integer :: a
    Integer :: b

    a = a + 1
    b = a + 2
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    references = psyir.walk(Reference)
    a_1 = references[0]

    # Check the basic initialisation with default setup.
    duc = DefinitionUseChain([a_1])
    assert len(duc._references) == 1
    assert duc._references[0] is a_1
    a_sig = a_1.get_signature_and_indices()[0]
    assert duc._reference_signatures[0] == a_sig
    assert duc._start_point is None
    assert duc._stop_point is None
    assert duc._references_abs_pos[a_sig] == a_1.abs_position
    assert len(duc._scope) == 1
    assert duc._scope[0] is routine

    # Test the control_flow_region setter
    duc = DefinitionUseChain([a_1], routine.children[0:2])
    assert len(duc._scope) == 2
    assert duc._scope[0] is routine.children[0]
    assert duc._scope[1] is routine.children[1]

    # Test the start and stop point setters
    duc = DefinitionUseChain([a_1], start_point=0, stop_point=1)
    assert duc._start_point == 0
    assert duc._stop_point == 1

    assert len(duc.uses) == 1
    assert len(duc.uses[a_sig]) == 0
    assert len(duc.defsout) == 1
    assert len(duc.defsout[a_sig]) == 0
    assert len(duc.killed) == 1
    assert len(duc.killed[a_sig]) == 0

    # Test exceptions when passed a non_list for various inputs.
    with pytest.raises(TypeError) as excinfo:
        duc = DefinitionUseChain("a")
    assert ("The 'references' argument passed into a DefinitionUseChain "
            "must be a list of References or a single Reference but found "
            "'str'" in str(excinfo.value))

    with pytest.raises(TypeError) as excinfo:
        duc = DefinitionUseChain([a_1], control_flow_region=2)
    assert ("The control_flow_region passed into a DefinitionUseChain "
            "must be a list but found 'int'." in str(excinfo.value))

    with pytest.raises(TypeError) as excinfo:
        duc = DefinitionUseChain([a_1], control_flow_region=[2])
    assert ("Each element of the control_flow_region passed into a "
            "DefinitionUseChain must be a Node but found a non-Node "
            "element. Full input is " in str(excinfo.value))

    # Check if we don't pass a routine child then we get the root
    sym = DataSymbol("sym", ScalarType.integer_type())
    r1 = Reference(sym)
    r2 = Reference(sym)
    assign = Assignment.create(r1, r2)
    duc = DefinitionUseChain([r1])
    assert duc._scope[0] is assign.lhs
    assert duc._scope[1] is assign.rhs

    # Test remaining TypeErrors
    with pytest.raises(TypeError) as excinfo:
        duc = DefinitionUseChain([r1], start_point="123")
    assert ("The start_point passed into a DefinitionUseChain must be an "
            "int but found 'str'." in str(excinfo.value))
    with pytest.raises(TypeError) as excinfo:
        duc = DefinitionUseChain([r1], stop_point="123")
    assert ("The stop_point passed into a DefinitionUseChain must be an "
            "int but found 'str'." in str(excinfo.value))
    with pytest.raises(TypeError) as excinfo:
        duc = DefinitionUseChain(["a", "b"])
    assert ("The 'references' argument passed into a DefinitionUseChain must "
            "be a Reference or list of References but found 'str'."
            in str(excinfo.value))

    # Create a containing schedule.
    code = """subroutine test
        integer :: r1
        r1 = 1
    end subroutine
    """
    psyir = fortran_reader.psyir_from_source(code)
    r1 = psyir.walk(Assignment)[0].lhs
    with pytest.raises(InternalError) as excinfo:
        duc = DefinitionUseChain([r1, Reference(sym)])
    assert ("All references provided into a DefinitionUseChain "
            "must have the same parent in the ancestor Schedule."
            in str(excinfo.value))

    # Check that we can create an empty DUC and the find_forward and
    # find_backward accesses don't crash either.
    duc = DefinitionUseChain([])
    assert duc.find_forward_accesses() == {}
    assert duc.find_backward_accesses() == {}


def test_definition_use_chain_is_basic_block(fortran_reader):
    """Test the is_basic_block property gives the correct result
    for various blocks."""
    code = """
subroutine foo(a, b)
real :: a, b, c, d, e, f
integer :: i

do j = 1, 10
    c = a + 1.0
    e = a**2
    f = cos(e)
    if(b > 3) then
       a = a + 1.0
       d = a * 2
    else
       d = a * 2
       do i = 1, 100
          a = a * 1.1
       end do
       a = a + 1.0
    end if
    d = cos(d)
end do
end subroutine foo"""

    psyir = fortran_reader.psyir_from_source(code)
    block1 = [psyir.walk(Routine)[0]]
    block2 = psyir.walk(IfBlock)[0].if_body.children[:]
    block3 = psyir.walk(IfBlock)[0].else_body.children[:]
    reference = psyir.walk(Reference)[0]

    # The full routine is not a basic block as it contains control flow.
    duc1 = DefinitionUseChain([reference], control_flow_region=block1)
    assert not duc1.is_basic_block

    # The if_body of the if statement is a basic block as it contains no
    # control flow.
    duc2 = DefinitionUseChain([reference], control_flow_region=block2)
    assert duc2.is_basic_block

    # The else_body of the if statement is not a basic block as it contains
    # control flow.
    duc3 = DefinitionUseChain([reference], control_flow_region=block3)
    assert not duc3.is_basic_block

    # Test that regiondirectives (e.g. OMPParallelDirective) don't count.
    code = """subroutine x
    integer :: i
    integer, dimension(100) :: arr

    do i = 1, 100
        arr(i) = i
    end do
    end subroutine
    """
    par_trans = OMPParallelTrans()
    psyir = fortran_reader.psyir_from_source(code)
    par_trans.apply(psyir.walk(Routine)[0].children[:])
    reference = psyir.walk(Reference)[0]
    parallel = psyir.walk(OMPParallelDirective)[0]
    duc = DefinitionUseChain([reference], control_flow_region=[parallel])
    assert not duc.is_basic_block

    # Test that SelectType nodes disqualify basic blocks.
    code = """subroutine x(a)
    class(*) :: a
    integer :: i

    i = 1
    select type(a)
       type is(integer)
          i = 1
    end select
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    reference = psyir.walk(Reference)[0]
    duc = DefinitionUseChain([reference])
    assert not duc.is_basic_block


def test_definition_use_chain_compute_forward_uses(fortran_reader):
    """ Test the _compute_forward_uses functionality."""

    # First test is a simple Reference with a following read.
    code = """
    subroutine x()
    integer :: a, b
    a = a + 1
    b = a
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    a_1 = psyir.walk(Reference)[0]
    # Check this is the lhs of the assignment
    assert a_1 is psyir.walk(Assignment)[0].lhs

    duc = DefinitionUseChain(
        [a_1], control_flow_region=[routine]
    )
    a_sig = a_1.get_signature_and_indices()[0]
    basic_block_list = routine.children[:]
    # Need to set the start point and stop points similar to what
    # forward_accesses would do
    duc._start_point = a_1.ancestor(Assignment).walk(Node)[-1].abs_position
    duc._stop_point = 100000000
    duc._compute_forward_uses(basic_block_list)
    assert len(duc.uses[a_sig]) == 1
    assert duc.uses[a_sig][0] is psyir.walk(Reference)[3]  # The rhs of b=a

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
    a_1 = psyir.walk(Reference)[1]

    duc = DefinitionUseChain(
        [a_1], control_flow_region=[routine]
    )
    a_sig = a_1.get_signature_and_indices()[0]
    basic_block_list = routine.children[:]
    # Need to set the start point and stop points similar to what
    # forward_accesses would do
    duc._start_point = a_1.ancestor(Assignment).walk(Node)[-1].abs_position
    duc._stop_point = 100000000
    duc._compute_forward_uses(basic_block_list)
    assert len(duc.uses[a_sig]) == 0
    assert len(duc.defsout[a_sig]) == 1
    assert len(duc.killed[a_sig]) == 0
    # The lhs of a = 2
    assert duc.defsout[a_sig][0] is psyir.walk(Reference)[2]

    # Finally test a Reference with a write then another write.
    # The defsout should be the final write and the first write should be
    # killed. The use in b=a is after a write so we should ignore it.
    code = """
    subroutine x()
    integer :: a, b, c
    c = a
    a = 2
    b = a
    a = 3
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    a_1 = psyir.walk(Reference)[1]

    duc = DefinitionUseChain(
        [a_1], control_flow_region=[routine]
    )
    a_sig = a_1.get_signature_and_indices()[0]
    basic_block_list = routine.children[:]
    # Need to set the start point and stop points similar to what
    # forward_accesses would do
    duc._start_point = a_1.ancestor(Assignment).walk(Node)[-1].abs_position
    duc._stop_point = 100000000
    duc._compute_forward_uses(basic_block_list)
    assert len(duc.uses[a_sig]) == 0
    assert len(duc.defsout[a_sig]) == 1
    assert len(duc.killed[a_sig]) == 1
    # The lhs of a = 3
    assert duc.defsout[a_sig][0] is psyir.walk(Reference)[5]
    # The lhs of a = 2
    assert duc.killed[a_sig][0] is psyir.walk(Reference)[2]


def test_definition_use_chain_find_basic_blocks(fortran_reader):
    """ Test the _find_basic_blocks functionality."""
    code = """
    subroutine x()
    use some_mod
    if (a) then
       b = c
       do i = 1, 20
         c = c + i
         if (d(i)) then
           e = c
         end if
       end do
    else if(f) then
       b = s
       do while( b < c )
         b = b * 2
       end do
       a = f
    end if
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    duc = DefinitionUseChain(
        [routine.walk(Reference)[0]], control_flow_region=[routine]
    )
    # Find the basic blocks.
    cfn, blocks = duc._find_basic_blocks(routine.children[:])
    ifblock = psyir.walk(IfBlock)[0]
    assert len(cfn) == 3
    assert cfn[0] is None
    assert cfn[1] is ifblock
    assert cfn[2] is ifblock
    assert len(blocks) == 3
    assert blocks[0][0] is ifblock.condition
    assert blocks[1][0] is ifblock.if_body.children[0]
    assert blocks[2][0] is ifblock.else_body.children[0]

    # Try for the basic blocks in the if_body
    cfn, blocks = duc._find_basic_blocks(ifblock.if_body.children[:])
    # Our blocks are the first assignment, the start/top/step expressions
    # and the loop body.
    assert len(cfn) == 3
    assert cfn[0] is None
    assert cfn[1] is None
    assert cfn[2] is ifblock.if_body.children[1]
    assert len(blocks) == 3
    assert len(blocks[0]) == 1
    assert blocks[0][0] is ifblock.if_body.children[0]
    assert len(blocks[1]) == 4
    assert blocks[1][0] is ifblock.if_body.children[1].start_expr
    assert blocks[1][1] is ifblock.if_body.children[1].stop_expr
    assert blocks[1][2] is ifblock.if_body.children[1].step_expr
    assert blocks[1][3] is ifblock.if_body.children[1].variable_reference
    assert blocks[2] == ifblock.if_body.children[1].loop_body.children[:]

    # Try for the basic blocks in the else_body. Since else if we have a
    # nested if.
    cfn, blocks = duc._find_basic_blocks(ifblock.else_body.children[:])
    assert len(cfn) == 2
    assert cfn[0] is None
    assert cfn[1] is ifblock.else_body.children[0]
    assert len(blocks) == 2
    assert blocks[0][0] is ifblock.else_body.children[0].condition
    assert blocks[1] == ifblock.else_body.children[0].if_body.children[:]

    # Now look inside the else if
    ifblock2 = ifblock.else_body.children[0]
    cfn, blocks = duc._find_basic_blocks(ifblock2.if_body.children[:])
    assert len(cfn) == 4
    assert cfn[0] is None
    assert cfn[1] is None
    assert cfn[2] is ifblock2.if_body.children[1]
    assert cfn[3] is None
    assert len(blocks) == 4
    assert blocks[0][0] is ifblock2.if_body.children[0]
    assert blocks[1][0] is ifblock2.if_body.children[1].condition
    assert blocks[2] == ifblock2.if_body.children[1].loop_body.children[:]
    assert blocks[3][0] is ifblock2.if_body.children[2]

    # Check if we're passed a Schedule into _find_basic_blocks we get whats
    # expected.
    cfn, blocks = duc._find_basic_blocks([ifblock2.if_body])
    assert len(cfn) == 4
    assert cfn[0] is None
    assert cfn[1] is None
    assert cfn[2] is ifblock2.if_body.children[1]
    assert cfn[3] is None
    assert len(blocks) == 4
    assert blocks[0][0] is ifblock2.if_body.children[0]
    assert blocks[1][0] is ifblock2.if_body.children[1].condition
    assert blocks[2] == ifblock2.if_body.children[1].loop_body.children[:]
    assert blocks[3][0] is ifblock2.if_body.children[2]

    # Find the basic blocks for a RegionDirective
    par_trans = OMPParallelTrans()
    par_trans.apply(psyir.walk(Routine)[0].children[:])
    cfn, blocks = duc._find_basic_blocks([routine.children[0]])
    assert len(cfn) == 1
    assert cfn[0] is None
    assert len(blocks) == 1
    assert len(blocks[0]) == 1
    assert blocks[0][0] is routine.children[0].children[0]

    # Add another assignment before the RegionDirective
    assign_copy = psyir.walk(Assignment)[0].copy()
    psyir.walk(Routine)[0].children.insert(0, assign_copy)
    cfn, blocks = duc._find_basic_blocks(routine.children[:])
    assert len(cfn) == 2
    assert cfn[0] is None
    assert len(blocks) == 2
    assert len(blocks[0]) == 1
    assert blocks[0][0] is routine.walk(Assignment)[0]
    assert len(blocks[1]) == 1
    assert blocks[1][0] is routine.walk(OMPParallelDirective)[0].dir_body


def test_definition_use_chain_find_basic_blocks_inside_loops(fortran_reader):
    """ Test the _find_basic_blocks functionality for blocks inside an
    outer-level loop"""
    code = """
    subroutine my_sub()
      integer :: ji
      integer :: jj
      integer :: i
      real, dimension(10,10) :: var1
      real, dimension(10) :: ztmp
      real, dimension(10) :: ztmp2

      do i = 1, 2, 1
        var1 = 1.0
        ztmp2 = 1.0
        if (i == 1) then
          do ji = 1, 10, 1
            do jj = 1, 10, 1
              ztmp(jj) = 3
            enddo
            do jj = 1, 10, 1
              var1(ji,jj) = ztmp(jj) * 2
            enddo
          enddo
        else
          do ji = 1, 10, 1
            do jj = 1, 10, 1
              var1(ji,jj) = ztmp(jj) * 2
            enddo
          enddo
        end if
      enddo

    end subroutine my_sub
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Get the DUC for the first ArrayRef, ztmp
    aref = psyir.walk(ArrayReference)[0]
    assert aref.symbol.name == "ztmp"
    duc = DefinitionUseChain(
        aref, control_flow_region=[routine]
    )
    cfn, blocks = duc._find_basic_blocks(routine.walk(Loop)[0].children[:])
    # The ifblock has to be in cfn twice, once with the contents of the if
    # and once with the contents of the else, as it may loop back to them
    ifblock = routine.walk(IfBlock)[0]
    assert cfn.count(ifblock) == 2
    assert blocks.count(ifblock.if_body.children[:]) == 1
    assert blocks.count(ifblock.else_body.children[:]) == 1


def test_definition_use_chains_select_type_basic_blocks(fortran_reader):
    '''Test that the _find_basic_blocks code works correctly when there are
    select type nodes.'''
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
    routine = psyir.walk(Routine)[0]
    duc = DefinitionUseChain(
        [routine.walk(Reference)[0]], control_flow_region=[routine]
    )
    # Find the basic blocks.
    cfn, blocks = duc._find_basic_blocks(routine.children[:])
    assigns = routine.walk(Assignment)
    select_type = routine.walk(SelectType)[0]
    type_guards = routine.walk(TypeGuard)
    assert len(blocks) == 5
    # First block is the i = 1 before the Select type.
    assert len(blocks[0]) == 1
    assert blocks[0][0] is assigns[0]
    assert cfn[0] is None

    # Second block is the SelectType selector expression.
    assert len(blocks[1]) == 1
    assert blocks[1][0] is select_type.selector
    assert cfn[1] is None

    # Third block is the first TypeGuard's body (the single assignment).
    assert len(blocks[2]) == 1
    assert blocks[2][0] is assigns[1]
    assert cfn[2] is type_guards[0]

    # Fourth block is the second TypeGuard's body (the single assignment).
    assert len(blocks[3]) == 1
    assert blocks[3][0] is assigns[2]
    assert cfn[3] is type_guards[1]

    # Last block is the i = 4 after the Select type.
    assert len(blocks[4]) == 1
    assert blocks[4][0] is assigns[3]
    assert cfn[4] is None


def test_definition_use_chain_find_forward_accesses_basic_example(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the basic functionality of the routine."""

    code = """
subroutine foo(a, b)
real, intent(inout) :: a
real, intent(inout) :: b
real :: c, d, e, f
c = a + 1.0
e = a**2
f = cos(e)
d = c + 2.0
c = d * a
b = c + d
call bar(c, b)
b = b + c
e = a**3
a = 2
end subroutine foo
subroutine bar(x, y)
real, intent(in) :: x
real, intent(inout) :: y
!x = x + 1.0
y = exp(x**2)
end subroutine bar
"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Creating use chain for the a in c = a + 1.0
    ref = routine.children[0].children[1].children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(
        ref, [routine]
    )
    reaches = chains.find_forward_accesses()
    # We find 3 results
    # the a in e = a**2 (assignment 2)
    # the a in c = d * a (assignment 4)
    # The call bar(c, b) as a isn't local and we can't guarantee its behaviour.
    assert len(reaches[a_sig]) == 3
    assert reaches[a_sig][0] is routine.walk(Assignment)[1].rhs.children[0]
    assert reaches[a_sig][1] is routine.walk(Assignment)[4].rhs.children[1]
    assert reaches[a_sig][2] is routine.walk(Call)[1]

    # Create use chain for d in d = c + 2.0
    ref = routine.children[3].lhs
    d_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref, [routine])
    reaches = chains.find_forward_accesses()
    # We should find 2 results
    # c = D * a (Assignment 5)
    # b = c + D (Assignment 6)
    assert reaches[d_sig][0] is routine.walk(Assignment)[4].rhs.children[0]
    assert reaches[d_sig][1] is routine.walk(Assignment)[5].rhs.children[1]
    assert len(reaches[d_sig]) == 2

    # Create use chain for c in c = d * a (Assignment 5)
    ref = routine.walk(Assignment)[4].lhs
    c_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref, [routine])
    reaches = chains.find_forward_accesses()
    # 2 results:
    # b = C + d (Assignment 6)
    # call bar(c, d) (The second Call)
    assert len(reaches[c_sig]) == 2
    assert reaches[c_sig][0] is routine.walk(Assignment)[5].rhs.children[0]
    assert reaches[c_sig][1] is routine.walk(Call)[1].arguments[0]


def test_definition_use_chain_find_forward_accesses_assignment(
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
    # Start chain from A = 1
    ref = routine.children[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()
    # We should find 3 results, all 3 references in
    # A = A * A
    assignment = routine.walk(Assignment)[1]
    assert len(reaches[a_sig]) == 3
    assert reaches[a_sig][0] is assignment.rhs.children[0]
    assert reaches[a_sig][1] is assignment.rhs.children[1]
    assert reaches[a_sig][2] is assignment.lhs


def test_definition_use_chain_find_forward_accesses_ifelse_example(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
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
    # Start the chain from a = 1.
    ref = routine.children[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()
    # TODO #2760 For now the if statement doesn't kill the accesses,
    # even though it will always be written to.
    assert len(reaches[a_sig]) == 4
    assert reaches[a_sig][0] is routine.walk(Assignment)[1].rhs.children[0]
    assert reaches[a_sig][1] is routine.walk(Assignment)[2].lhs
    assert reaches[a_sig][2] is routine.walk(Assignment)[3].lhs
    assert reaches[a_sig][3] is routine.walk(Assignment)[4].rhs.children[0]

    # Also check that a = 3 forward access is not a = 4.
    a_3 = routine.children[2].if_body.children[0].lhs
    a_sig = a_3.get_signature_and_indices()[0]
    a_4 = routine.children[2].else_body.children[0].rhs
    chains = DefinitionUseChain([a_3])
    reaches = chains.find_forward_accesses()
    assert len(reaches[a_sig]) == 1
    assert reaches[a_sig][0] is not a_4


def test_definition_use_chain_find_forward_accesses_loop_example(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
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
    # Start the chain from b = A +2.
    ref = routine.children[1].loop_body.children[1].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    # We should have 3 reaches
    # First two are A = A + i
    # Second is c = a + b
    assert len(reaches) == 3
    assert (
        reaches[0] is routine.walk(Assignment)[1].rhs.children[0]
    )
    assert reaches[1] is routine.walk(Assignment)[1].lhs
    assert reaches[2] is routine.walk(Assignment)[3].rhs.children[0]

    # Check if we access a loop variable
    code = """
    subroutine x()
    integer :: a, b, c, d, e, f, i

    i = 1231
    do i = 1, 100
       a = a + i
       b = a + 2
    end do
    c = a + b
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from I = 1231.
    ref = routine.children[0].lhs
    i_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[i_sig]
    # We should have 1 reaches
    assert len(reaches) == 1
    # The result is the loop variable
    assert reaches[0] is routine.walk(Loop)[0].variable_reference


def test_definition_use_chain_find_forward_accesses_while_loop_example(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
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
    ref = routine.walk(Assignment)[2].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]

    assert len(reaches) == 3
    assert reaches[0] is routine.walk(WhileLoop)[0].condition.children[0]
    assert (
        reaches[1] is routine.walk(Assignment)[2].rhs.children[0]
    )
    assert reaches[2] is routine.walk(Assignment)[2].lhs


def test_definition_use_chain_forward_accesses_nested_loop_example(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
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
    ref = loops[1].loop_body.children[0].rhs.children[1]
    b_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[b_sig]
    # Results should be A = A + 3 and the a < i condition
    assert reaches[0] is loops[0].condition.children[0]
    assert reaches[1] is loops[0].walk(Assignment)[0].rhs.children[0]
    assert reaches[2] is loops[0].walk(Assignment)[0].lhs
    assert reaches[3] is loops[1].walk(Assignment)[0].rhs.children[1]
    assert len(reaches) == 4


def test_definition_use_chain_find_forward_accesses_structure_example(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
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
    ref = routine.walk(Assignment)[0].lhs
    sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Assignment)[2].lhs


def test_definition_use_chain_find_forward_accesses_no_control_flow_example(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the behaviour for a simple case with no control flow with
    an assignment."""
    code = """
    subroutine x()
    integer :: a
    a = a + 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Assignment)[0].lhs


def test_definition_use_chain_find_forward_accesses_no_control_flow_example2(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the behaviour for a simple case with no control flow with
    two assignments where the first assignment should kill the dependencies.
    """
    code = """
    subroutine x()
    integer :: a
    a = a + 2
    a = 3
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].rhs.children[0]
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Assignment)[0].lhs


def test_definition_use_chain_find_forward_accesses_codeblock(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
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
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(CodeBlock)[0].children[0]


def test_definition_use_chain_find_forward_accesses_codeblock_and_call_nlocal(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the behaviour for a simple case with a CodeBlock and a Call, and
    where the variable is not a local variable."""
    code = """
    subroutine x()
    use some_mod
    a = a + 2
    print *, a
    call b(a)
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(CodeBlock)[0].children[0]


def test_definition_use_chain_find_forward_accesses_codeblock_and_call_cflow(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the behaviour for a simple case with a CodeBlock and a Call inside
    control flow, and where the variable is not a local variable."""
    code = """
    subroutine x()
    use some_mod
    a = a + 2
    if(cond) then
      print *, a
      call b(a)
    end if
    call c(a)
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 2
    assert reaches[0] is routine.walk(CodeBlock)[0].children[0]
    assert reaches[1] is routine.walk(Call)[1]


def test_definition_use_chain_find_forward_accesses_codeblock_and_call_local(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the behaviour for a simple case with a CodeBlock and a Call, and
    where the variable is a local variable."""
    code = """
    subroutine x()
    use some_mod
    integer :: a
    a = a + 2
    print *, a
    call b(a)
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(CodeBlock)[0].children[0]


def test_definition_use_chain_find_forward_accesses_call_and_codeblock_nlocal(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the behaviour for a simple case with a Call then a Codeblock, and
    where the variable is not a local variable."""
    code = """
    subroutine x()
    use some_mod
    a = a + 2
    call b(a)
    print *, a
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Call)[0]


def test_definition_use_chains_goto_statement(
    fortran_reader,
):
    """Tests that we get an error when a region contains a GOTO statement."""
    code = """
    subroutine x()
    integer :: a
    a = a + 2
    print *, a
    GOTO 100
    100 a = a + 3
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    chains = DefinitionUseChain([routine.walk(Assignment)[0].lhs])
    with pytest.raises(NotImplementedError) as excinfo:
        chains.find_forward_accesses()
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
    # Start the chain from A = a +i.
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    # We should have 3 reaches
    # First two are A = A + i
    # Second is c = a + b
    assert len(reaches) == 3
    assert (
        reaches[0] is routine.walk(Assignment)[1].rhs.children[0]
    )
    assert reaches[1] is routine.walk(Assignment)[1].lhs
    assert reaches[2] is routine.walk(Assignment)[3].rhs.children[0]
    pytest.xfail(reason="Issue #2760: DefinitionUseChains should not search "
                        "again in a loop when there is a guaranteed exit "
                        "statement")


def test_definition_use_chains_cycle_statement(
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
       a = b * 4
       cycle
       b = a + 2
    end do
    c = a + b
    end subroutine x"""

    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    # Start the chain from A = a +i.
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    # We should have 4 reaches
    # First two are A = A + i
    # Then A = b * 4
    # Then c = A + b
    assert len(reaches) == 4
    assert (
        reaches[0] is routine.walk(Assignment)[1].rhs.children[0]
    )
    assert reaches[1] is routine.walk(Assignment)[1].lhs
    assert reaches[2] is routine.walk(Assignment)[2].lhs
    assert reaches[3] is routine.walk(Assignment)[4].rhs.children[0]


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
    # Start the chain from A = a +i.
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    # We should have 4 reaches
    # First two are A = A + i
    # Then A = b + 4
    # Then c = A + b
    assert len(reaches) == 4
    assert (
        reaches[0] is routine.walk(Assignment)[1].rhs.children[0]
    )
    assert reaches[1] is routine.walk(Assignment)[1].lhs
    assert reaches[2] is routine.walk(Assignment)[2].lhs
    assert reaches[3] is routine.walk(Assignment)[4].rhs.children[0]


def test_forward_accesses_unsupported_type_assignments(fortran_reader):
    """Test the code works as expected for unsupported types in an
    assignment."""
    code = """subroutine test
    integer, pointer :: a
    integer, pointer :: b
    integer, target :: c
    integer :: d
    a = 1
    d = 1
    b => c
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    # Start the chain from a = 1.
    assigns = psyir.walk(Assignment)
    ref = assigns[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    # Check datatypes.
    assert isinstance(ref.datatype, UnsupportedType)
    assert isinstance(assigns[2].rhs.datatype, UnsupportedType)
    assert isinstance(assigns[2].lhs.datatype, UnsupportedType)
    assert len(reaches) == 2
    # First reached is the rhs of the b => c assignment.
    assert reaches[0] is assigns[2].rhs
    # Second reached is the lhs of the b => c assignment.
    assert reaches[1] is assigns[2].lhs
    # Check that we don't find the UnsupportedType if we start from a
    # known datatype
    ref = assigns[1].lhs
    d_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[d_sig]
    assert not isinstance(ref.datatype, UnsupportedType)
    assert len(reaches) == 0


def test_forward_accesses_unsupported_type_pure_call_arg(fortran_reader):
    """Test the behaviour for a pure Call with an Unsupported type as an
    argument."""
    code = """
    pure subroutine y(in)
        integer :: in
        in = in + 1
    end subroutine y
    subroutine x(a, b)
    integer, target:: a
    integer :: b
    integer, pointer :: c
    a = 2
    b = 1
    call y(c)
    a = a + 2
    c = 2
    call y(c)
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[1]
    # Start the chain from a = 2.
    assigns = routine.walk(Assignment)
    ref = assigns[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()
    # Check the datatypes
    assert isinstance(ref.datatype, UnsupportedType)
    assert isinstance(routine.walk(Call)[0].arguments[0].datatype,
                      UnsupportedType)
    assert len(reaches[a_sig]) == 1
    # The result is the c argument of the pure call.
    assert reaches[a_sig][0] is routine.walk(Call)[0].arguments[0]
    # Test also from b = 1
    ref2 = assigns[1].lhs
    b_sig = ref2.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref2)
    reaches = chains.find_forward_accesses()
    assert not isinstance(ref2.datatype, UnsupportedType)
    assert len(reaches[b_sig]) == 0


def test_forward_accesses_lhs_unsupported_type_rhs_supported_type(
    fortran_reader
):
    """Check that an access on the lhs still gets found if the rhs is a
    supported type."""
    code = """subroutine x
    integer :: i
    integer, pointer :: b, c

    b = 1
    i = c
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    # Start the chain from b = 1.
    assigns = psyir.walk(Assignment)
    ref = assigns[0].lhs
    b_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[b_sig]
    # Check datatypes
    assert isinstance(ref.datatype, UnsupportedType)
    assert isinstance(assigns[1].rhs.datatype, UnsupportedType)
    assert len(reaches) == 1
    assert reaches[0] is assigns[1].rhs


def test_forward_accesses_supported_types_ignore_unsupported_types(
    fortran_reader
):
    """Test that we don't update supported type uses with
    unsupported types."""
    code = """subroutine x
    integer :: i, j
    integer, pointer :: b, c

    i = 1
    b = 1
    j = c
    b = c
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    # Start the chain from i = 1.
    assigns = psyir.walk(Assignment)
    ref = assigns[0].lhs
    i_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[i_sig]

    # Check the unsupported datatypes.
    assert isinstance(assigns[1].lhs.datatype, UnsupportedType)
    assert isinstance(assigns[2].rhs.datatype, UnsupportedType)
    assert len(reaches) == 0


def test_forward_accesses_multiple_supported_types_ignore_unsupported_types(
    fortran_reader
):
    """Test that we don't update unsupported type uses with unsupported
    types with multiple inputs"""
    code = """subroutine x
    integer :: i, j
    integer, pointer :: b, c

    j = i + b
    b = c
    j = c
    b = c
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    # Start the chain from j = i + b
    assigns = psyir.walk(Assignment)
    i_ref = assigns[0].rhs.children[0]
    i_sig = i_ref.get_signature_and_indices()[0]
    b_ref = assigns[0].rhs.children[1]
    chains = DefinitionUseChain([i_ref, b_ref])
    reaches = chains.find_forward_accesses()[i_sig]
    # Check unsupported type datatypes.
    assert isinstance(assigns[1].lhs.datatype, UnsupportedType)
    assert isinstance(assigns[1].rhs.datatype, UnsupportedType)
    assert len(reaches) == 0


def test_forward_accesses_unsupported_types_if_condition(fortran_reader):
    """Test we get the correct unsupported type access when we have a
    reference not as a child of an Assignment or Call, e.g. an if condition."""
    code = """subroutine x
    integer, target :: a
    integer :: b
    logical, pointer :: c

    a = 1
    b = 2
    if(c) then
       b = 1
       a = 2
    end if
    end subroutine x
    """
    psyir = fortran_reader.psyir_from_source(code)
    # Start the chain from a = 1.
    assigns = psyir.walk(Assignment)
    a_ref = assigns[0].lhs
    a_sig = a_ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(a_ref)
    reaches = chains.find_forward_accesses()[a_sig]
    # Check datatypes
    assert isinstance(a_ref.datatype, UnsupportedType)
    assert isinstance(psyir.walk(IfBlock)[0].condition.datatype,
                      UnsupportedType)
    assert len(reaches) == 2
    # The first reached is the condition of the if statement.
    assert reaches[0] is psyir.walk(IfBlock)[0].condition
    # The second reached is the a = 2 assignment lhs
    assert reaches[1] is assigns[3].lhs
    # Test also from b = 2
    b_ref = assigns[1].lhs
    b_sig = b_ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(b_ref)
    reaches = chains.find_forward_accesses()[b_sig]
    assert len(reaches) == 1
    assert reaches[0] is assigns[2].lhs


def test_forward_accesses_unsupported_types_in_codeblock(fortran_reader):
    """Test that if we have an unsupported type in a Codeblock then we count
    as a read/write for all the unsupported type input references."""
    code = """subroutine x
    integer, target :: a
    integer :: b
    logical, pointer :: c

    a = 1
    print *, b, c
    a = 2
    print *, c
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    # Start the chain from a = 1.
    ref = psyir.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    # Check the datatype of a
    assert isinstance(ref.datatype, UnsupportedType)
    assert len(reaches) == 1
    assert reaches[0] is psyir.walk(CodeBlock)[0]


def test_definition_use_chains_forward_accesses_multiple_routines(
    fortran_reader,
):
    '''Test the forward_accesses function doesn't find accesses outside of the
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
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 0


def test_definition_use_chains_forward_accesses_empty_schedules(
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
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 3
    assert reaches[0] is routine.walk(Assignment)[1].rhs.children[0]
    assert reaches[1] is routine.walk(Assignment)[1].rhs.children[1]
    assert reaches[2] is routine.walk(Assignment)[1].lhs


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

    a = 1
    b = func(lbound(a))
    end subroutine
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[0].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 0


def test_definition_use_chains_multiple_ancestor_loops(
    fortran_reader,
):
    '''Test the case where we have multiple ancestor loops
    with accesses.'''
    code = """
    subroutine test
        integer, dimension(100) :: a
        integer :: i, j, k
        do i = 1, 100
            a(i) = 1
            do j = 1, 100
                a(j) = 2
                do k = 1, 100
                  a(k) = 3
                end do
            end do
        end do
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    ref = routine.walk(Assignment)[1].lhs
    a_sig = ref.get_signature_and_indices()[0]
    chains = DefinitionUseChain(ref)
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 3
    assert reaches[0] is routine.walk(Assignment)[0].lhs
    assert reaches[1] is routine.walk(Assignment)[1].lhs
    assert reaches[2] is routine.walk(Assignment)[2].lhs


def test_definition_use_chain_find_forward_accesses_pure_call(
    fortran_reader,
):
    """Functionality test for the find_forward_accesses routine. This
    tests the behaviour for a pure subrotuine call."""
    code = """
    pure subroutine y(in)
        integer :: in
        in = in + 1
    end subroutine y
    subroutine x(a, b)
    integer :: a, b
    a = 2
    b = 1
    call y(b)
    a = a + 2
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[1]
    # Start from the lhs of the first assignment
    lhs_assign1 = routine.walk(Assignment)[0].lhs
    a_sig = lhs_assign1.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs_assign1])
    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 2
    # Should find the a in the rhs of a = a + 2 and the lhs.
    rhs_assign3 = routine.walk(Assignment)[2].rhs.children[0]
    lhs_assign3 = routine.walk(Assignment)[2].lhs
    assert reaches[0] is rhs_assign3
    assert reaches[1] is lhs_assign3

    # Start from lhs of b = 1
    lhs_assign2 = routine.walk(Assignment)[1].lhs
    b_sig = lhs_assign2.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs_assign2])
    reaches = chains.find_forward_accesses()[b_sig]
    assert len(reaches) == 1
    # result is first argument of the pure subroutine call
    argument = routine.walk(Call)[0].children[1]
    assert reaches[0] is argument


def test_forward_accesses_nested_loop(fortran_reader):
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
    routine = psyir.walk(Routine)[0]
    lhs = routine.walk(Assignment)[0].lhs
    l_sig = lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs])
    reaches = chains.find_forward_accesses()[l_sig]
    assert len(reaches) == 1


def test_forward_accesses_multiple_elements(fortran_reader):
    """Test that if we have multiple inputs we get multiple outputs as
    expected."""
    code = """subroutine x
    integer :: i,j,k,l,m

    i = j + k
    j = l
    m = k
    k = i
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    assigns = routine.walk(Assignment)
    rhs = assigns[0].rhs
    chains = DefinitionUseChain([rhs.children[0],
                                 rhs.children[1]])
    reaches = chains.find_forward_accesses()
    jsig, _ = rhs.children[0].get_signature_and_indices()
    ksig, _ = rhs.children[1].get_signature_and_indices()

    assert len(reaches[jsig]) == 1
    assert reaches[jsig][0] is assigns[1].lhs
    assert len(reaches[ksig]) == 2
    assert reaches[ksig][0] is assigns[2].rhs
    assert reaches[ksig][1] is assigns[3].lhs


def test_if_else_behaviour(fortran_reader):
    ''' Test to ensure that with nested if/else statements the DUC
    don't find incorrect dependencies from else blocks.'''

    code = """subroutine test
    integer , dimension(100, 100, 100) :: some_array
    logical :: tmp, tmp2, tmp3
    integer :: i, j, k

    if(tmp) then
        if(tmp2) then
          do i = 1, 100
            do j = 1, 100
              do k = 1, 100
                if(tmp3 .or. some_array(1,4,9)) then
                  some_array(1,4,9) = i * k * j
                end if
              end do
            end do
          end do
        else
            do i = 1, 100
              do j = 1, 100
                do k = 1, 100
                  some_array(i,k,j) = i + j + k
                end do
              end do
            end do
        end if
    else if (.not. tmp) then
      do i = 1, 100
        do j = 1, 100
          do k = 1, 100
            some_array(i,j,k) = i*k*j
          end do
        end do
      end do
    end if
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)
    references = psyir.walk(Reference)
    # Find the next accesses of some_array(1,4,9) from
    # the lhs of the first assignment.
    next_accesses = references[7].next_accesses()

    # The next accesses should be the some_array(1,4,9) access in
    # if(tmp3 .or. some_array(1, 4, 9) and to the same reference.
    # Both are due to the containing do k = 1, 100 loop. We musn't
    # find any accesses to the some_array writes in the else_bodies
    # of the containing IfBlock nodes
    assert len(next_accesses) == 2
    assert next_accesses[0] is references[6]
    assert next_accesses[1] is references[7]


def test_forward_accesses_select_type(fortran_reader):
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

    # Test for i = 1 lhs. Should have 3 next accesses to all of the
    # following accesses to i
    next_accesses = references[0].next_accesses()

    assert len(next_accesses) == 3
    # The second reference in the list is a, the rest are the is in order.
    assert next_accesses[0] is references[2]
    assert next_accesses[1] is references[3]
    assert next_accesses[2] is references[4]

    # Test for i = 2 lhs. Should only have one next access to
    # the i = 4.
    next_accesses = references[2].next_accesses()
    assert len(next_accesses) == 1
    assert next_accesses[0] is references[4]

    # Verify that an UnsupportedType selector in select type(a) is treated as
    # an inquiry and not as a read/alias of another UnsupportedType variable.
    code = """subroutine test(a, b)
    class(*), allocatable :: a
    integer, target :: b
    integer :: i

    b = 1
    select type(a)
        type is(integer)
            i = 2
    end select
    b = 3
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    assigns = psyir.walk(Assignment)
    assert assigns[0].lhs.next_accesses() == [assigns[2].lhs]
    assert assigns[2].lhs.previous_accesses() == [assigns[0].lhs]


def test_forward_accesses_select_type_inside_loop(fortran_reader):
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

    # Test for i = 1 lhs. Should have 3 next accesses to all of the
    # following accesses to i, unchanged as to when there is no loop.
    next_accesses = references[0].next_accesses()

    assert len(next_accesses) == 3
    # The second reference in the list is a, the rest are the is in order.
    assert next_accesses[0] is references[3]
    assert next_accesses[1] is references[4]
    assert next_accesses[2] is references[5]

    # Test for i = 2 lhs. Should have next accesses to any of the references
    # inside the select type and i = 4.
    next_accesses = references[3].next_accesses()
    assert len(next_accesses) == 3
    # The second reference in the list is a, the rest are the is in order.
    assert next_accesses[0] is references[3]
    assert next_accesses[1] is references[4]
    assert next_accesses[2] is references[5]


def test_forward_access_loop_var(fortran_reader):
    ''' Test that the DUCs find a loop variable when searching
    for forward_accesses.'''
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
    lhs = routine.walk(Assignment)[0].lhs
    l_sig = lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs])
    reaches = chains.find_forward_accesses()[l_sig]
    assert len(reaches) == 1
    assert reaches[0] is routine.walk(Loop)[0].variable_reference


def test_forward_accesses_case_keeps_correct_control_flow(fortran_reader):
    ''' Test that the DUCs do forward accesses correctly with complex control
    flow including empty if statements.'''
    psyir = fortran_reader.psyir_from_source("""
    subroutine test
    integer :: a, i

    do i = 1, 10
    b = a
    end do
    if (i > 2) then
       a = 2
    end if
    if (i == 3) then

    end if
    a = 9
    end subroutine
    """)

    routine = psyir.walk(Routine)[0]
    assigns = routine.walk(Assignment)
    a_rhs = assigns[0].rhs
    a_sig = a_rhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([a_rhs])

    # Forward accesses should find itself, followed by the A = 2 in the first
    # Block, and the final A = 9.

    reaches = chains.find_forward_accesses()[a_sig]
    assert len(reaches) == 3
    assert reaches[0] is a_rhs
    assert reaches[1] is assigns[1].lhs
    assert reaches[2] is assigns[2].lhs


def test_forward_accesses_loop_declarations_order(fortran_reader):
    ''' Test that the DUCs do forward accesses correctly when the start,
    stop, step and loop variable are all the same symbol'''
    psyir = fortran_reader.psyir_from_source("""
    subroutine test
    integer :: i

    i = 0
    do i = i, i, i

    end do
    end subroutine test""")

    routine = psyir.walk(Routine)[0]
    assign = routine.walk(Assignment)[0]
    lhs = assign.lhs
    i_sig = lhs.get_signature_and_indices()[0]
    chains = DefinitionUseChain([lhs])
    loop = routine.walk(Loop)[0]

    reaches = chains.find_forward_accesses()[i_sig]
    # The DUCs find the start/stop/step then the variable, as these are
    # all read before the variable is written to.
    assert len(reaches) == 4
    assert reaches[0] is loop.start_expr
    assert reaches[1] is loop.stop_expr
    assert reaches[2] is loop.step_expr
    assert reaches[3] is loop.variable_reference
