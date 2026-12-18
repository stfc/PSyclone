# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Performs py.test tests on the IfBlock PSyIR node. '''

import pytest

from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.backend.fortran import FortranWriter
from psyclone.psyir.nodes import (
    Assignment,
    IfBlock,
    Literal,
    Reference,
    Return,
    Schedule,
)
from psyclone.psyir.symbols import DataSymbol, ScalarType
from psyclone.tests.utilities import check_links
from psyclone.utils import colored


def test_if_block_annotations():
    '''The constructor accepts user-defined annotation tags.'''
    node = IfBlock(annotations=["user_tag"])
    assert node.annotations == ["user_tag"]


def test_ifblock_node_str():
    ''' Check the node_str method of the IfBlock class.'''
    colouredif = colored("If", IfBlock._colour)

    ifblock = IfBlock()
    output = ifblock.node_str()
    assert colouredif+"[]" in output

    ifblock = IfBlock(annotations=['was_elseif'])
    output = ifblock.node_str()
    assert colouredif+"[annotations='was_elseif']" in output


def test_ifblock_view_indices():
    ''' Check that the view() method only displays indices on the nodes
    in the body (and else body) of an IfBlock. '''
    colouredif = colored("If", IfBlock._colour)
    colouredreturn = colored("Return", Return._colour)
    colouredref = colored("Reference", Reference._colour)
    condition = Reference(
        DataSymbol('condition1', ScalarType.real_single_type()))
    then_content = [Return()]
    ifblock = IfBlock.create(condition, then_content)
    output = ifblock.view()
    # Check that we only prepend child indices where it makes sense
    assert colouredif + "[]" in output
    assert "0: " + colouredreturn in output
    assert ": " + colouredref not in output


def test_ifblock_can_be_printed():
    '''Test that an IfBlock instance can always be printed (i.e. is
    initialised fully)'''
    condition = Reference(DataSymbol('condition1', ScalarType.boolean_type()))
    then_content = [Return()]
    ifblock = IfBlock.create(condition, then_content)

    assert "If[]\n" in str(ifblock)
    assert "condition1" in str(ifblock)  # Test condition is printed
    assert "Return[]" in str(ifblock)  # Test if_body is printed


def test_ifblock_properties():
    '''Test that an IfBlock node properties can be retrieved'''
    ifblock = IfBlock()

    # Condition can't be retrieved before it is added as a child.
    with pytest.raises(InternalError) as err:
        _ = ifblock.condition
    assert ("IfBlock malformed or incomplete. It should have "
            "at least 2 children, but found 0." in str(err.value))

    ref1 = Reference(DataSymbol('condition1', ScalarType.boolean_type()),
                     parent=ifblock)
    ifblock.addchild(ref1)

    # If_body can't be retrieved before is added as a child.
    with pytest.raises(InternalError) as err:
        _ = ifblock.if_body
    assert ("IfBlock malformed or incomplete. It should have "
            "at least 2 children, but found 1." in str(err.value))

    sch = Schedule()
    ifblock.addchild(sch)
    ret = Return()
    sch.addchild(ret)

    # Now we can retrieve the condition and the if_body, but else is empty
    assert ifblock.condition is ref1
    assert ifblock.if_body[0] is ret
    assert not ifblock.else_body

    sch2 = Schedule()
    ifblock.addchild(sch2)
    ret2 = Return()
    sch2.addchild(ret2)

    # Now we can retrieve else_body
    assert ifblock.else_body[0] is ret2


def test_ifblock_create():
    '''Test that the create method in an IfBlock class correctly creates
    an IfBlock instance.

    '''
    # Without an else clause.
    if_condition = Literal('true', ScalarType.boolean_type())
    if_body = [Assignment.create(
        Reference(DataSymbol("tmp", ScalarType.real_single_type())),
        Literal("0.0", ScalarType.real_single_type())),
               Assignment.create(
                   Reference(
                        DataSymbol("tmp2", ScalarType.real_single_type())),
                   Literal("1.0", ScalarType.real_single_type()))]
    ifblock = IfBlock.create(if_condition, if_body)
    if_schedule = ifblock.children[1]
    assert isinstance(if_schedule, Schedule)
    check_links(ifblock, [if_condition, if_schedule])
    check_links(if_schedule, if_body)
    result = FortranWriter().ifblock_node(ifblock)
    assert result == ("if (.true.) then\n"
                      "  tmp = 0.0\n"
                      "  tmp2 = 1.0\n"
                      "end if\n")

    # With an else clause.
    if_condition = Literal('true', ScalarType.boolean_type())
    if_body = [Assignment.create(
        Reference(DataSymbol("tmp", ScalarType.real_single_type())),
        Literal("0.0", ScalarType.real_single_type())),
               Assignment.create(
                   Reference(
                        DataSymbol("tmp2", ScalarType.real_single_type())),
                   Literal("1.0", ScalarType.real_single_type()))]
    else_body = [Assignment.create(
                     Reference(DataSymbol("tmp",
                                          ScalarType.real_single_type())),
                     Literal("1.0", ScalarType.real_single_type())),
                 Assignment.create(
                     Reference(DataSymbol("tmp2",
                                          ScalarType.real_single_type())),
                     Literal("0.0", ScalarType.real_single_type()))]
    ifblock = IfBlock.create(if_condition, if_body, else_body)
    if_schedule = ifblock.children[1]
    assert isinstance(if_schedule, Schedule)
    else_schedule = ifblock.children[2]
    assert isinstance(else_schedule, Schedule)
    check_links(ifblock, [if_condition, if_schedule, else_schedule])
    check_links(if_schedule, if_body)
    check_links(else_schedule, else_body)
    result = FortranWriter().ifblock_node(ifblock)
    assert result == ("if (.true.) then\n"
                      "  tmp = 0.0\n"
                      "  tmp2 = 1.0\n"
                      "else\n"
                      "  tmp = 1.0\n"
                      "  tmp2 = 0.0\n"
                      "end if\n")


def test_ifblock_if_else_chain(fortran_reader):
    '''Check that an if/else-if/else chain is returned as condition/body
    pairs, including the no-else and terminal-else cases. Construct the
    IfBlocks by parsing Fortran source.
    '''
    # An if without an else returns only its own condition and body.
    psyir = fortran_reader.psyir_from_source('''
    subroutine test_no_else(i)
      integer :: i
      if (i == 1) then
        return
      end if
    end subroutine test_no_else
    ''')
    ifblock = psyir.walk(IfBlock)[0]
    branches = ifblock.if_else_chain()
    assert len(branches) == 1
    assert branches[0][0] is ifblock.condition
    assert branches[0][1] is ifblock.if_body

    # A regular else is represented by a None condition and its Schedule.
    psyir = fortran_reader.psyir_from_source('''
    subroutine test_else(i)
      integer :: i
      if (i == 1) then
        return
      else
        return
      end if
    end subroutine test_else
    ''')
    ifblock = psyir.walk(IfBlock)[0]
    branches = ifblock.if_else_chain()
    assert len(branches) == 2
    assert branches[0][0] is ifblock.condition
    assert branches[0][1] is ifblock.if_body
    assert branches[1][0] is None
    assert branches[1][1] is ifblock.else_body

    # A single nested IfBlock in the else Schedule is treated as an else-if.
    psyir = fortran_reader.psyir_from_source('''
    subroutine test_else_if(i)
      integer :: i
      if (i == 1) then
        return
      else if (i == 2) then
        return
      else if (i == 3) then
        return
      else
        return
      end if
    end subroutine test_else_if
    ''')
    ifblocks = psyir.walk(IfBlock)
    ifblock, else_if, final_if = ifblocks
    branches = ifblock.if_else_chain()
    assert len(branches) == 4
    assert branches[0][0] is ifblock.condition
    assert branches[0][1] is ifblock.if_body
    assert branches[1][0] is else_if.condition
    assert branches[1][1] is else_if.if_body
    assert branches[2][0] is final_if.condition
    assert branches[2][1] is final_if.if_body
    assert branches[3][0] is None
    assert branches[3][1] is final_if.else_body


def test_ifblock_create_invalid():
    '''Test that the create method in an IfBlock class raises the expected
    exception if the provided input is invalid.

    '''
    if_condition = Literal('true', ScalarType.boolean_type())
    if_body = [Assignment.create(
        Reference(DataSymbol("tmp", ScalarType.real_single_type())),
        Literal("0.0", ScalarType.real_single_type()))]

    # if_condition not a Node.
    with pytest.raises(GenerationError) as excinfo:
        _ = IfBlock.create("True", if_body)
    assert ("Item 'str' can't be child 0 of 'If'. The valid format is: "
            "'DataNode, Schedule [, Schedule]'.") in str(excinfo.value)

    # One or more if body not a Node.
    if_body_err = [Assignment.create(
        Reference(DataSymbol("tmp", ScalarType.real_single_type())),
        Literal("0.0", ScalarType.real_single_type())), "invalid"]
    with pytest.raises(GenerationError) as excinfo:
        _ = IfBlock.create(if_condition, if_body_err)
    assert ("Item 'str' can't be child 1 of 'Schedule'. The valid format is: "
            "'[Statement]*'.") in str(excinfo.value)

    # If body not a list.
    with pytest.raises(GenerationError) as excinfo:
        _ = IfBlock.create(if_condition, "invalid")
    assert ("if_body argument in create method of IfBlock class should be a "
            "list but found 'str'.") in str(excinfo.value)

    # One of more of else_body not a Node.
    if_condition = Literal('true', ScalarType.boolean_type())
    if_body = [Assignment.create(
        Reference(DataSymbol("tmp", ScalarType.real_single_type())),
        Literal("0.0", ScalarType.real_single_type()))]

    else_body_err = [Assignment.create(
        Reference(DataSymbol("tmp", ScalarType.real_single_type())),
        Literal("1.0", ScalarType.real_single_type())), "invalid"]
    with pytest.raises(GenerationError) as excinfo:
        _ = IfBlock.create(if_condition, if_body, else_body_err)
    assert ("Item 'str' can't be child 1 of 'Schedule'. The valid format is: "
            "'[Statement]*'.") in str(excinfo.value)

    # Else body not a list.
    with pytest.raises(GenerationError) as excinfo:
        _ = IfBlock.create(if_condition, if_body, "invalid")
    assert ("else_body argument in create method of IfBlock class should be a "
            "list but found 'str'.") in str(excinfo.value)


def test_ifblock_children_validation():
    '''Test that children added to IfBlock are validated. IfBlock accepts
    DataNodes for the children 0 to 2 and a Schedule for child 3.

    '''
    ifblock = IfBlock()
    if_condition = Literal('true', ScalarType.boolean_type())
    if_body = Schedule()
    else_body = Schedule()

    # First child
    with pytest.raises(GenerationError) as excinfo:
        ifblock.addchild(if_body)
    assert ("Item 'Schedule' can't be child 0 of 'If'. The valid format is: "
            "'DataNode, Schedule [, Schedule]'." in str(excinfo.value))
    ifblock.addchild(if_condition)

    # Second child
    with pytest.raises(GenerationError) as excinfo:
        ifblock.addchild(if_condition)
    assert ("Item 'Literal' can't be child 1 of 'If'. The valid format is: "
            "'DataNode, Schedule [, Schedule]'." in str(excinfo.value))
    ifblock.addchild(if_body)

    # Third child
    with pytest.raises(GenerationError) as excinfo:
        ifblock.addchild(if_condition)
    assert ("Item 'Literal' can't be child 2 of 'If'. The valid format is: "
            "'DataNode, Schedule [, Schedule]'." in str(excinfo.value))
    ifblock.addchild(else_body)

    # Additional children
    with pytest.raises(GenerationError) as excinfo:
        ifblock.addchild(else_body)
    assert ("Item 'Schedule' can't be child 3 of 'If'. The valid format is: "
            "'DataNode, Schedule [, Schedule]'." in str(excinfo.value))


def test_ifblock_next_accesses_condition(fortran_reader):
    '''Test the next_accesses finds the next_accesses for references
    in the ifblock's condition correctly.'''

    code = """subroutine test
    integer :: i, j, k, l

    if(i > 3) then
        j = 1
    else
        k = 1
    end if
    l = i
    i = 1
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    ifblock = psyir.walk(IfBlock)[0]
    accesses = ifblock.next_accesses()
    # The next_accesses are the two accesses to i after the ifblock.
    assert len(accesses) == 2
    assigns = psyir.walk(Assignment)
    assert accesses[0] is assigns[2].rhs
    assert accesses[1] is assigns[3].lhs

    # Check that accesses within the ifblock aren't found.
    code = """subroutine test
    integer :: i, j, k
    if (i > 3) then
        i = 2
    else
        i = 4
    end if
    k = 1
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    ifblock = psyir.walk(IfBlock)[0]
    accesses = ifblock.next_accesses()
    assert len(accesses) == 0


def test_ifblock_next_accesses_bodies(fortran_reader):
    '''Test the next_accesses method finds the next_accesses for
    references in the ifblock's bodies.'''
    code = """subroutine test
    integer :: i, j, k, l
    if(i > 3) then
        j = 1
    else
        k = 1
    end if
    l = j
    l = l + k
    j = 3
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    ifblock = psyir.walk(IfBlock)[0]
    accesses = ifblock.next_accesses()
    assigns = psyir.walk(Assignment)
    assert len(accesses) == 3
    # First access after the ifblock to j.
    assert accesses[0] is assigns[2].rhs
    # First access after the ifblock to k.
    assert accesses[2] is assigns[3].rhs.children[1]
    # Write access after the ifblock to j.
    assert accesses[1] is assigns[4].lhs


def test_ifblock_previous_accesses_condition(fortran_reader):
    '''Test the previous_accesses finds the previous_accesses for references
    in the ifblock's condition correctly.'''

    code = """subroutine test
    integer :: i, j, k, l

    i = 1
    l = i
    if(i > 3) then
        j = 1
    else
        k = 1
    end if
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    ifblock = psyir.walk(IfBlock)[0]
    accesses = ifblock.previous_accesses()
    # The previous_accesses are the two accesses to i after the ifblock.
    assert len(accesses) == 2
    assigns = psyir.walk(Assignment)
    assert accesses[0] is assigns[1].rhs
    assert accesses[1] is assigns[0].lhs

    # Check that accesses within the ifblock aren't found.
    code = """subroutine test
    integer :: i, j, k
    k = 1
    if (i > 3) then
        i = 2
    else
        i = 4
    end if
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    ifblock = psyir.walk(IfBlock)[0]
    accesses = ifblock.previous_accesses()
    assert len(accesses) == 0


def test_ifblock_previous_accesses_bodies(fortran_reader):
    '''Test the previous_accesses method finds the previous_accesses for
    references in the ifblock's bodies.'''
    code = """subroutine test
    integer :: i, j, k, l
    j = 3
    l = l + k
    l = j
    if(i > 3) then
        j = 1
    else
        k = 1
    end if
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    ifblock = psyir.walk(IfBlock)[0]
    accesses = ifblock.previous_accesses()
    assigns = psyir.walk(Assignment)
    assert len(accesses) == 3
    # First access after the ifblock to j.
    assert accesses[0] is assigns[2].rhs
    # First access after the ifblock to k.
    assert accesses[2] is assigns[1].rhs.children[1]
    # Write access after the ifblock to j.
    assert accesses[1] is assigns[0].lhs
