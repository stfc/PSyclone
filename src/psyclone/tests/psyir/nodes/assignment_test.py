# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Performs py.test tests on the Assignment PSyIR node. '''

import pytest
from psyclone.core import Signature, AccessType
from psyclone.errors import InternalError, GenerationError
from psyclone.psyir.backend.fortran import FortranWriter
from psyclone.psyir.nodes import (
    Assignment, Reference, Literal, ArrayReference, Range, StructureReference,
    ArrayOfStructuresReference, IntrinsicCall)
from psyclone.psyir.symbols import (
    DataSymbol, ScalarType, Symbol, ArrayType, StructureType, DataTypeSymbol)
from psyclone.tests.utilities import check_links
from psyclone.utils import colored


def test_assignment_node_str():
    ''' Check the node_str method of the Assignment class.'''
    assignment = Assignment()
    coloredtext = colored("Assignment", Assignment._colour)
    assert coloredtext+"[]" in assignment.node_str()


def test_assignment_can_be_printed():
    '''Test that an Assignment instance can always be printed (i.e. is
    initialised fully)'''
    assignment = Assignment()
    assert "Assignment[]\n" in str(assignment)


def test_assignment_semantic_navigation():
    '''Test that the Assignment navigation properties reference the expected
    children'''
    assignment = Assignment()

    # lhs should fail if first child is not present
    with pytest.raises(InternalError) as err:
        _ = assignment.lhs
    assert "' malformed or incomplete. It needs at least 1 child to have " \
        "a lhs." in str(err.value)

    ref = Reference(DataSymbol("a", ScalarType.real_single_type()),
                    parent=assignment)
    assignment.addchild(ref)

    # rhs should fail if second child is not present
    with pytest.raises(InternalError) as err:
        _ = assignment.rhs
    assert " malformed or incomplete. It needs at least 2 children to have " \
        "a rhs." in str(err.value)

    lit = Literal("1", ScalarType.integer_single_type(), assignment)
    assignment.addchild(lit)
    assert assignment.lhs is assignment._children[0]
    assert assignment.rhs is assignment._children[1]


def test_assignment_create():
    '''Test that the create method in the Assignment class correctly
    creates an Assignment instance.

    '''
    lhs = Reference(DataSymbol("tmp", ScalarType.real_single_type()))
    rhs = Literal("0.0", ScalarType.real_single_type())
    assignment = Assignment.create(lhs, rhs)
    assert assignment.is_literal_assignment
    check_links(assignment, [lhs, rhs])
    result = FortranWriter().assignment_node(assignment)
    assert result == "tmp = 0.0\n"


def test_assignment_children_validation():
    '''Test that children added to assignment are validated. Assignment
    accepts just 2 children and both are DataNodes.

    '''
    # Create method with lhs not a Node.
    with pytest.raises(GenerationError) as excinfo:
        _ = Assignment.create("invalid",
                              Literal("0.0", ScalarType.real_single_type()))
    assert ("Item 'str' can't be child 0 of 'Assignment'. The valid format "
            "is: 'DataNode, DataNode'.") in str(excinfo.value)

    # Create method with rhs not a Node.
    with pytest.raises(GenerationError) as excinfo:
        _ = Assignment.create(
            Reference(DataSymbol("tmp", ScalarType.real_single_type())),
            "invalid")
    assert ("Item 'str' can't be child 1 of 'Assignment'. The valid format "
            "is: 'DataNode, DataNode'.") in str(excinfo.value)

    # Direct assignment of a 3rd children
    assignment = Assignment.create(
        Reference(DataSymbol("tmp", ScalarType.real_single_type())),
        Literal("0.0", ScalarType.real_single_type()))
    with pytest.raises(GenerationError) as excinfo:
        assignment.children.append(
            Literal("0.0", ScalarType.real_single_type()))
    assert ("Item 'Literal' can't be child 2 of 'Assignment'. The valid format"
            " is: 'DataNode, DataNode'.") in str(excinfo.value)


def test_is_array_assignment():
    '''test that the is_array_assignment method behaves as expected,
    returning true if the LHS of the assignment has an array range
    access.

    '''
    one = Literal("1.0", ScalarType.real_type())
    int_one = Literal("1", ScalarType.integer_type())
    int_ten = Literal("10", ScalarType.integer_type())

    # lhs is an array reference with a range
    array_type = ArrayType(ScalarType.real_type(), [10, 10])
    symbol = DataSymbol("x", array_type)
    x_range = Range.create(int_one, int_ten.copy(), int_one.copy())
    array_ref = ArrayReference.create(symbol, [x_range, int_one.copy()])
    assignment = Assignment.create(array_ref, one.copy())
    assert assignment.is_array_assignment is True
    assert assignment.is_literal_assignment

    # Check when lhs consists of various forms of structure access
    grid_type = StructureType.create(
        [
            StructureType.ComponentType(
                "dx",
                ScalarType.real_single_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "dy",
                ScalarType.real_single_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
        ]
    )
    grid_type_symbol = DataTypeSymbol("grid_type", grid_type)
    # Create the definition of the 'field_type', contains array of grid_types
    field_type_def = StructureType.create(
        [
            StructureType.ComponentType(
                "data",
                ArrayType(ScalarType.real_single_type(), [10]),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "sub_meshes",
                ArrayType(grid_type_symbol, [3]),
                Symbol.Visibility.PUBLIC,
                None,
            ),
        ]
    )
    field_type_symbol = DataTypeSymbol("field_type", field_type_def)
    field_symbol = DataSymbol("wind", field_type_symbol)

    # Array reference to component of derived type using a range
    lbound = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.LBOUND,
        [StructureReference.create(field_symbol, ["data"]),
         ("dim", int_one.copy())])
    ubound = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.UBOUND,
        [StructureReference.create(field_symbol, ["data"]),
         ("dim", int_one.copy())])
    my_range = Range.create(lbound, ubound)

    data_ref = StructureReference.create(field_symbol, [("data", [my_range])])
    assign = Assignment.create(data_ref, one.copy())
    assert assign.is_array_assignment is True

    # Access to slice of 'sub_meshes': wind%sub_meshes(1:3)%dx = 1.0
    sub_range = Range.create(int_one.copy(),
                             Literal("3", ScalarType.integer_type()))
    dx_ref = StructureReference.create(field_symbol, [("sub_meshes",
                                                       [sub_range]), "dx"])
    sub_assign = Assignment.create(dx_ref, one.copy())
    assert sub_assign.is_array_assignment is True

    # Create an array of these derived types and assign to a slice:
    # chi(1:10)%data(1) = 1.0
    field_bundle_symbol = DataSymbol("chi", ArrayType(field_type_symbol, [3]))
    fld_range = Range.create(int_one.copy(),
                             Literal("10", ScalarType.integer_type()))
    fld_ref = ArrayOfStructuresReference.create(field_bundle_symbol,
                                                [fld_range],
                                                [("data", [int_one.copy()])])
    fld_assign = Assignment.create(fld_ref, one.copy())
    assert fld_assign.is_array_assignment is True

    # When the slice has two operator ancestors, none of which are a reduction
    # e.g y(1, INT(ABS(map(:, 1)))) = 1.0
    int_array_type = ArrayType(ScalarType.integer_single_type(), [10, 10])
    map_sym = DataSymbol("map", int_array_type)
    lbound1 = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.LBOUND,
        [Reference(map_sym), ("dim", int_one.copy())])
    ubound1 = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.UBOUND,
        [Reference(map_sym), ("dim", int_one.copy())])
    my_range1 = Range.create(lbound1, ubound1)
    abs_op = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.ABS,
        [ArrayReference.create(map_sym, [my_range1, int_one.copy()])])
    int_op = IntrinsicCall.create(IntrinsicCall.Intrinsic.INT, [abs_op])
    assignment = Assignment.create(
        ArrayReference.create(symbol, [int_one.copy(), int_op]),
        one.copy())
    assert assignment.is_array_assignment is True


def test_array_assignment_with_reduction():
    '''Test that we correctly identify an array assignment when it is the
    result of a reduction from an array that returns an array. Test
    when we need to look up the PSyIR tree through multiple intrinsics
    from the array access to find the reduction.
    The example is: x(1, MAXVAL(SIN(map(:, :)))) = 1.0

    '''
    one = Literal("1.0", ScalarType.real_type())
    int_one = Literal("1", ScalarType.integer_type())
    int_two = Literal("2", ScalarType.integer_type())
    int_array_type = ArrayType(ScalarType.integer_single_type(), [10, 10])
    map_sym = DataSymbol("map", int_array_type)
    array_type = ArrayType(ScalarType.real_type(), [10, 10])
    symbol = DataSymbol("x", array_type)
    lbound1 = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.LBOUND,
        [Reference(map_sym), ("dim", int_one.copy())])
    ubound1 = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.UBOUND,
        [Reference(map_sym), ("dim", int_one.copy())])
    my_range1 = Range.create(lbound1, ubound1)
    lbound2 = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.LBOUND,
        [Reference(map_sym), ("dim", int_two.copy())])
    ubound2 = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.UBOUND,
        [Reference(map_sym), ("dim", int_two.copy())])
    my_range2 = Range.create(lbound2, ubound2)
    bsum_op = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.SIN,
        [ArrayReference.create(map_sym, [my_range1, my_range2])])
    maxval_op = IntrinsicCall.create(IntrinsicCall.Intrinsic.MAXVAL, [bsum_op])
    assignment = Assignment.create(
        ArrayReference.create(symbol, [int_one.copy(), maxval_op]),
        one.copy())
    if not assignment.is_array_assignment:
        # is_array_assignment should return True
        pytest.xfail(reason="#1799 needs typing of PSyIR expressions")


def test_is_not_array_assignment():
    '''Test that is_array_assignment correctly rejects things that aren't
    an assignment to an array range.

    '''
    int_one = Literal("1", ScalarType.integer_single_type())
    one = Literal("1.0", ScalarType.real_type())
    var = DataSymbol("x", ScalarType.real_type())
    reference = Reference(var)

    # lhs is not an array
    assignment = Assignment.create(reference, one)
    assert assignment.is_array_assignment is False

    # lhs is an array reference but has no range
    array_type = ArrayType(ScalarType.real_type(), [10, 10])
    symbol = DataSymbol("y", array_type)
    array_ref = Reference(symbol)
    assignment = Assignment.create(array_ref, one.copy())
    assert assignment.is_array_assignment is False

    # lhs is an array reference but the single index value is obtained
    # using an array range, y(1, SUM(map(:), 1)) = 1.0
    int_array_type = ArrayType(ScalarType.integer_single_type(), [10])
    map_sym = DataSymbol("map", int_array_type)
    start = IntrinsicCall.create(IntrinsicCall.Intrinsic.LBOUND,
                                 [Reference(map_sym), ("dim", int_one.copy())])
    stop = IntrinsicCall.create(IntrinsicCall.Intrinsic.UBOUND,
                                [Reference(map_sym), ("dim", int_one.copy())])
    my_range = Range.create(start, stop)
    sum_op = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.SUM,
        [ArrayReference.create(map_sym, [my_range]), ("dim", int_one.copy())])
    assignment = Assignment.create(
        ArrayReference.create(symbol, [int_one.copy(), sum_op]),
        one.copy())
    assert assignment.is_array_assignment is False

    # When the slice has two operator ancestors, one of which is a reduction
    # e.g y(1, SUM(ABS(map(:)), 1)) = 1.0
    abs_op = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.ABS,
        [ArrayReference.create(map_sym, [my_range.copy()])])
    sum_op2 = IntrinsicCall.create(
        IntrinsicCall.Intrinsic.SUM, [abs_op, ("dim", int_one.copy())])
    assignment = Assignment.create(
        ArrayReference.create(symbol, [int_one.copy(), sum_op2]),
        one.copy())
    assert assignment.is_array_assignment is False

    # lhs is a scalar member of a structure
    grid_type = StructureType.create(
        [
            StructureType.ComponentType(
                "dx",
                ScalarType.real_single_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "dy",
                ScalarType.real_single_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
        ]
    )
    grid_type_symbol = DataTypeSymbol("grid_type", grid_type)
    grid_sym = DataSymbol("grid", grid_type_symbol)
    assignment = Assignment.create(StructureReference.create(grid_sym, ["dx"]),
                                   one.copy())
    assert assignment.is_array_assignment is False


def test_pointer_assignment():
    ''' Test that pointer assignments work as expected '''
    lhs = Reference(Symbol("var1"))
    rhs = Reference(Symbol("var2"))

    # Constructors and creators
    assignment1 = Assignment(is_pointer=True)
    assignment1.addchild(lhs.copy())
    assignment1.addchild(rhs.copy())
    assert not assignment1.is_literal_assignment
    assignment2 = Assignment.create(lhs, rhs, is_pointer=True)
    assert not assignment2.is_literal_assignment
    not_pointer = Assignment.create(lhs.copy(), rhs.copy())
    assert not not_pointer.is_literal_assignment

    # Getters, equality and copy
    assert assignment1.is_pointer
    assert assignment2.is_pointer
    assert assignment2.copy().is_pointer
    assert not not_pointer.is_pointer
    assert assignment1 == assignment2
    assert assignment1.copy() == assignment2
    assert assignment1 != not_pointer
    assert assignment1 != 3

    # Str and setter
    assert "Assignment[is_pointer=True]" in str(assignment1)
    with pytest.raises(TypeError) as err:
        assignment1.is_pointer = None
    assert ("is_pointer must be a boolean but got 'NoneType'"
            in str(err.value))
    assignment1.is_pointer = False
    assert "Assignment[]" in str(assignment1)


def test_reference_accesses(fortran_reader):
    ''' Test the assignment.reference_accesses implementation
    '''
    psyir = fortran_reader.psyir_from_source(
        '''program test_prog
             integer :: g(10)
             g(1) = g + 1
             g(g(1)) = 1
             g(:) = 1
           end program test_prog''')
    assigns = psyir.walk(Assignment)
    # Check that the lhs has been converted to a write
    assigns[0].reference_accesses()[Signature('g')].is_written()

    # Test nested references to the same symbol (first there is the inner
    # READ to g, followed by the WRITE to the outer g)
    accesses = assigns[1].reference_accesses()
    assert accesses[Signature('g')][0].node == assigns[1].lhs.indices[0]
    assert accesses[Signature('g')][0].access_type == AccessType.READ
    assert accesses[Signature('g')][1].node == assigns[1].lhs
    assert accesses[Signature('g')][1].access_type == AccessType.WRITE


def test_next_accesses(fortran_reader):
    ''' Test the assignment.next_accesses function.'''
    # Start with a basic test where the assignment just has a single
    # Reference.
    psyir = fortran_reader.psyir_from_source(
        """program test
            integer :: a
            a = 1
            a = a + 1
        end program"""
    )
    assigns = psyir.walk(Assignment)

    reaches = assigns[0].next_accesses()
    sig = assigns[0].lhs.get_signature_and_indices()[0]
    assert len(reaches) == 1
    assert len(reaches[sig]) == 2
    assert reaches[sig][0] is assigns[1].rhs.children[0]
    assert reaches[sig][1] is assigns[1].lhs

    # Next test multiple References to different symbols in the
    # Assignment
    psyir = fortran_reader.psyir_from_source(
        """program test
            integer :: a
            integer :: b
            a = b
            a = a + 1
            b = 2
        end program"""
    )
    assigns = psyir.walk(Assignment)
    reaches = assigns[0].next_accesses()
    a_sig = assigns[0].lhs.get_signature_and_indices()[0]
    b_sig = assigns[0].rhs.get_signature_and_indices()[0]
    assert len(reaches) == 2
    assert len(reaches[a_sig]) == 2
    assert reaches[a_sig][0] is assigns[1].rhs.children[0]
    assert reaches[a_sig][1] is assigns[1].lhs
    assert len(reaches[b_sig]) == 1
    assert reaches[b_sig][0] is assigns[2].lhs

    # Test References inside an inquiry function are ignored
    psyir = fortran_reader.psyir_from_source(
        """program test
            integer :: a
            integer :: b
            integer, dimension(100) :: c
            a = b + size(c)
            c = 1
        end program"""
    )
    assigns = psyir.walk(Assignment)
    reaches = assigns[0].next_accesses()
    a_sig = assigns[0].lhs.get_signature_and_indices()[0]
    b_sig = assigns[0].rhs.children[0].get_signature_and_indices()[0]
    assert len(reaches) == 2
    assert len(reaches[a_sig]) == 0
    assert len(reaches[b_sig]) == 0


def test_previous_accesses(fortran_reader):
    ''' Test the assignment.previous_accesses function.'''
    # Start with a basic test where the assignment just has a single
    # Reference.
    psyir = fortran_reader.psyir_from_source(
        """program test
            integer :: a
            a = a + 1
            a = 1
        end program"""
    )
    assigns = psyir.walk(Assignment)

    reaches = assigns[1].previous_accesses()
    sig = assigns[0].lhs.get_signature_and_indices()[0]
    assert len(reaches) == 1
    assert len(reaches[sig]) == 1
    assert reaches[sig][0] is assigns[0].lhs

    # Next test multiple References to different symbols in the
    # Assignment
    psyir = fortran_reader.psyir_from_source(
        """program test
            integer :: a
            integer :: b
            b = 2
            a = a + 1
            a = b
        end program"""
    )
    assigns = psyir.walk(Assignment)
    reaches = assigns[2].previous_accesses()
    a_sig = assigns[2].lhs.get_signature_and_indices()[0]
    b_sig = assigns[2].rhs.get_signature_and_indices()[0]
    assert len(reaches) == 2
    assert len(reaches[a_sig]) == 1
    assert reaches[a_sig][0] is assigns[1].lhs
    assert len(reaches[b_sig]) == 1
    assert reaches[b_sig][0] is assigns[0].lhs

    # Test References inside an inquiry function are ignored
    psyir = fortran_reader.psyir_from_source(
        """program test
            integer :: a
            integer :: b
            integer, dimension(100) :: c
            c = 1
            a = b + size(c)
        end program"""
    )
    assigns = psyir.walk(Assignment)
    reaches = assigns[1].previous_accesses()
    a_sig = assigns[1].lhs.get_signature_and_indices()[0]
    b_sig = assigns[1].rhs.children[0].get_signature_and_indices()[0]
    assert len(reaches) == 2
    assert len(reaches[a_sig]) == 0
    assert len(reaches[b_sig]) == 0


def test_pointer_multireference_next_accesses(fortran_reader):
    """Multiple pointer references must not crash the DUC, and we need to
    find both a and d for a and b when searching from an Assignment in full."""
    psyir = fortran_reader.psyir_from_source("""
        subroutine test
            integer, target :: x=1, y=2, z=3
            integer, pointer :: a, b, d
            integer :: c

            a => x
            b => y
            d => z
            c = a + b
            a = d
        end subroutine test
    """)
    assigns = psyir.walk(Assignment)

    accesses = assigns[-2].next_accesses()
    c_sig = assigns[-2].lhs.get_signature_and_indices()[0]
    a_sig = assigns[-2].rhs.children[0].get_signature_and_indices()[0]
    b_sig = assigns[-2].rhs.children[1].get_signature_and_indices()[0]
    assert len(accesses[c_sig]) == 0
    assert len(accesses[a_sig]) == 2
    assert accesses[a_sig][0] is assigns[-1].rhs
    assert accesses[a_sig][1] is assigns[-1].lhs
    assert len(accesses[b_sig]) == 2
    assert accesses[b_sig][0] is assigns[-1].rhs
    assert accesses[b_sig][1] is assigns[-1].lhs


def test_pointer_multireference_prev_accesses(fortran_reader):
    """Multiple pointer references must not crash the DUC, and we need to
    find a for a and b when searching from an Assignment in full."""
    psyir = fortran_reader.psyir_from_source("""
        subroutine test
            integer, target :: x=1, y=2, z=3
            integer, pointer :: a, b, d
            integer :: c

            a => x
            b => y
            d => z
            a = d
            c = a + b
            a => x
            b => y
            d => z
        end subroutine test
    """)
    assigns = psyir.walk(Assignment)

    accesses = assigns[-4].previous_accesses()
    c_sig = assigns[-4].lhs.get_signature_and_indices()[0]
    a_sig = assigns[-4].rhs.children[0].get_signature_and_indices()[0]
    b_sig = assigns[-4].rhs.children[1].get_signature_and_indices()[0]
    assert len(accesses[c_sig]) == 0
    assert len(accesses[a_sig]) == 1
    assert accesses[a_sig][0] is assigns[-5].lhs
    assert len(accesses[b_sig]) == 1
    assert accesses[b_sig][0] is assigns[-5].lhs


def test_all_written_signatures_end_their_chains_next_accesses(
        fortran_reader
):
    """When we have multiple references in an assignment, each signature
    must stop at its first guaranteed write."""
    psyir = fortran_reader.psyir_from_source("""
        subroutine test(a, b, c)
            integer :: a, b, c
            a = b
            a = 1
            b = 1
            if (b > 0) c = b
        end subroutine test
    """)
    assigns = psyir.walk(Assignment)
    accesses = assigns[0].next_accesses()
    a_sig = assigns[0].lhs.get_signature_and_indices()[0]
    b_sig = assigns[0].rhs.get_signature_and_indices()[0]
    assert len(accesses[a_sig]) == 1
    assert accesses[a_sig][0] is assigns[1].lhs
    assert len(accesses[b_sig]) == 1
    assert accesses[b_sig][0] is assigns[2].lhs


def test_all_written_signatures_end_their_chains_prev_accesses(
        fortran_reader
):
    """When we have multiple references in an assignment, each signature
    must stop at its first guaranteed write."""
    psyir = fortran_reader.psyir_from_source("""
        subroutine test(a, b, c)
            integer :: a, b, c
            if (b > 0) c = b
            a = 1
            b = 1
            a = b
        end subroutine test
    """)
    assigns = psyir.walk(Assignment)
    accesses = assigns[-1].previous_accesses()
    a_sig = assigns[-1].lhs.get_signature_and_indices()[0]
    b_sig = assigns[-1].rhs.get_signature_and_indices()[0]
    assert len(accesses[a_sig]) == 1
    assert accesses[a_sig][0] is assigns[1].lhs
    assert len(accesses[b_sig]) == 1
    assert accesses[b_sig][0] is assigns[2].lhs
