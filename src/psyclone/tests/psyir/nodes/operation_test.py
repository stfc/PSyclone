# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Performs pytest tests on the Operation PSyIR node and its
sub-classes.

'''

import pytest

from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.backend.fortran import FortranWriter
from psyclone.psyir.nodes import (
    ArrayReference,
    Assignment,
    BinaryOperation,
    DataNode,
    IntrinsicCall,
    Literal,
    Range,
    Reference,
    Return,
    StructureReference,
    UnaryOperation,
)
from psyclone.psyir.symbols import (
    ArrayType,
    DataSymbol,
    DataTypeSymbol,
    ScalarType,
    StructureType,
    Symbol,
    UnresolvedType,
    UnsupportedFortranType,
)
from psyclone.tests.utilities import check_links
from psyclone.utils import colored


# Test BinaryOperation class
def test_binaryoperation_initialization():
    ''' Check the initialization method of the BinaryOperation class works
    as expected.'''

    with pytest.raises(TypeError) as err:
        _ = BinaryOperation("not an operator")
    assert "BinaryOperation operator argument must be of type " \
           "BinaryOperation.Operator but found" in str(err.value)
    bop = BinaryOperation(BinaryOperation.Operator.ADD)
    assert bop._operator is BinaryOperation.Operator.ADD
    assert not bop._has_explicit_grouping  # Defaults to False

    bop = BinaryOperation(BinaryOperation.Operator.ADD,
                          has_explicit_grouping=True)
    assert bop._has_explicit_grouping  # But can be set to True


def test_binaryoperation_operator():
    '''Test that the operator property returns the binaryoperator in the
    binaryoperation.

    '''
    binary_operation = BinaryOperation(BinaryOperation.Operator.ADD)
    assert binary_operation.operator == BinaryOperation.Operator.ADD


def test_binaryoperation_has_explicit_grouping():
    ''' Check the setter/getter methods of the has_explicit_grouping' of
    BinaryOperation.'''

    bop = BinaryOperation(BinaryOperation.Operator.ADD)
    assert not bop.has_explicit_grouping

    with pytest.raises(TypeError) as err:
        bop.has_explicit_grouping = "3"
    assert ("BinaryOperation.has_explicit_grouping must be boolean, but "
            "found 'str'.") in str(err.value)

    # Try valid setter/getter
    bop.has_explicit_grouping = True
    assert bop.has_explicit_grouping


def test_binaryoperation_node_str():
    ''' Check the node_str method of the Binary Operation class.'''
    binary_operation = BinaryOperation(BinaryOperation.Operator.ADD)
    op1 = Literal("1", ScalarType.integer_single_type())
    op2 = Literal("1", ScalarType.integer_single_type())
    binary_operation.addchild(op1)
    binary_operation.addchild(op2)
    coloredtext = colored("BinaryOperation", BinaryOperation._colour)
    assert coloredtext+"[operator:'ADD']" in binary_operation.node_str()


def test_binaryoperation_can_be_printed():
    '''Test that a Binary Operation instance can always be printed (i.e. is
    initialised fully)'''
    binary_operation = BinaryOperation(BinaryOperation.Operator.ADD)
    assert "BinaryOperation[operator:'ADD']" in str(binary_operation)
    op1 = Literal("1", ScalarType.integer_single_type())
    op2 = Literal("2", ScalarType.integer_single_type())
    binary_operation.addchild(op1)
    binary_operation.addchild(op2)
    # Check the node children are also printed
    assert ("Literal[value:'1', Scalar<INTEGER, SINGLE>]\n"
            in str(binary_operation))
    assert ("Literal[value:'2', Scalar<INTEGER, SINGLE>]"
            in str(binary_operation))


def test_binaryoperation_create():
    '''Test that the create method in the BinaryOperation class correctly
    creates a BinaryOperation instance.

    '''
    lhs = Reference(DataSymbol("tmp1", ScalarType.real_single_type()))
    rhs = Reference(DataSymbol("tmp2", ScalarType.real_single_type()))
    oper = BinaryOperation.Operator.ADD
    binaryoperation = BinaryOperation.create(oper, lhs, rhs)
    assert not binaryoperation._has_explicit_grouping
    check_links(binaryoperation, [lhs, rhs])
    result = FortranWriter().binaryoperation_node(binaryoperation)
    assert result == "tmp1 + tmp2"

    # Check with the optional has_explicit_grouping parameter
    binaryoperation = BinaryOperation.create(
        oper, lhs.copy(), rhs.copy(), has_explicit_grouping=True)
    assert binaryoperation.has_explicit_grouping


def test_binaryoperation_create_invalid():
    '''Test that the create method in a BinaryOperation class raises the
    expected exception if the provided input is invalid.

    '''
    ref1 = Reference(DataSymbol("tmp1", ScalarType.real_single_type()))
    ref2 = Reference(DataSymbol("tmp2", ScalarType.real_single_type()))
    add = BinaryOperation.Operator.ADD

    # oper not a BinaryOperation.Operator.
    with pytest.raises(GenerationError) as excinfo:
        _ = BinaryOperation.create("invalid", ref1, ref2)
    assert ("operator argument in create method of BinaryOperation class "
            "should be a PSyIR BinaryOperation Operator but found 'str'."
            in str(excinfo.value))

    # lhs not a Node.
    with pytest.raises(GenerationError) as excinfo:
        _ = BinaryOperation.create(add, "invalid", ref2)
    assert ("Item 'str' can't be child 0 of 'BinaryOperation'. The valid "
            "format is: 'DataNode, DataNode'.") in str(excinfo.value)

    # rhs not a Node.
    with pytest.raises(GenerationError) as excinfo:
        _ = BinaryOperation.create(add, ref1, "invalid")
    assert ("Item 'str' can't be child 1 of 'BinaryOperation'. The valid "
            "format is: 'DataNode, DataNode'.") in str(excinfo.value)


def test_binaryoperation_children_validation():
    '''Test that children added to BinaryOperation are validated.
    BinaryOperations accept 2 DataNodes as children.

    '''
    operation = BinaryOperation(BinaryOperation.Operator.ADD)
    literal1 = Literal("1", ScalarType.integer_single_type())
    literal2 = Literal("2", ScalarType.integer_single_type())
    literal3 = Literal("3", ScalarType.integer_single_type())
    statement = Return()

    # Statements are not valid
    with pytest.raises(GenerationError) as excinfo:
        operation.addchild(statement)
    assert ("Item 'Return' can't be child 0 of 'BinaryOperation'. The valid "
            "format is: 'DataNode, DataNode'.") in str(excinfo.value)

    # First DataNodes is valid, but not subsequent ones
    operation.addchild(literal1)
    operation.addchild(literal2)
    with pytest.raises(GenerationError) as excinfo:
        operation.addchild(literal3)
    assert ("Item 'Literal' can't be child 2 of 'BinaryOperation'. The valid "
            "format is: 'DataNode, DataNode'.") in str(excinfo.value)


def test_binaryop_scalar_datatype():
    '''Test the datatype property of BinaryOperation for scalar arguments.'''
    ref1 = Reference(DataSymbol("tmp1", ScalarType.real_single_type()))
    ref2 = Reference(DataSymbol("tmp2", ScalarType.real_single_type()))
    oper = BinaryOperation.Operator.ADD
    binaryoperation = BinaryOperation.create(oper, ref1, ref2)
    assert binaryoperation.datatype == ScalarType.real_single_type()
    iref1 = Reference(DataSymbol("itmp1", ScalarType.integer_single_type()))
    binop2 = BinaryOperation.create(oper, ref1.copy(), iref1)
    assert binop2.datatype == ScalarType.real_single_type()
    iref2 = Reference(DataSymbol("itmp2", ScalarType.integer_single_type()))
    binop3 = BinaryOperation.create(oper, iref1.copy(), iref2)
    assert binop3.datatype == ScalarType.integer_single_type()
    cref1 = Reference(DataSymbol("rtmp1", ScalarType.complex_single_type()))
    binop4 = BinaryOperation.create(oper, ref1.copy(), cref1)
    assert binop4.datatype == ScalarType.complex_single_type()
    # When any one of the arguments is of UnsupportedType then we know
    # nothing about the type of the result.
    uref1 = Reference(
        DataSymbol("trouble",
                   UnsupportedFortranType("real, volatile :: trouble")))
    binop4 = BinaryOperation.create(oper, iref1.copy(), uref1)
    assert isinstance(binop4.datatype, UnresolvedType)
    binop5 = BinaryOperation.create(BinaryOperation.Operator.EQ,
                                    iref1.copy(), iref2.copy())
    assert binop5.datatype == ScalarType.boolean_type()
    # Non-numeric type as operand of numerical operation.
    binop6 = BinaryOperation.create(
        oper, iref1.copy(),
        Reference(DataSymbol("switch",
                             ScalarType.boolean_type())))
    with pytest.raises(TypeError) as err:
        _ = binop6.datatype
    assert ("Invalid argument(s) of type(s) '['Intrinsic.BOOLEAN']' to "
            "numerical operation 'Operator.ADD' in 'itmp1 + switch'. "
            "Currently only ScalarType.Intrinsic.REAL/INTEGER/COMPLEX are "
            "supported" in str(err.value))


def test_binaryop_operands():
    '''Test the operand property of BinaryOperation.'''
    ref1 = Reference(DataSymbol("tmp1", ScalarType.real_single_type()))
    ref2 = Reference(DataSymbol("tmp2", ScalarType.real_single_type()))
    oper = BinaryOperation.Operator.ADD
    binaryoperation = BinaryOperation.create(oper, ref1, ref2)
    operands = binaryoperation.operands
    assert operands == (ref1, ref2)


def test_binaryop_array_datatype():
    '''Test the datatype property of BinaryOperation for array arguments.'''
    arrtype = ArrayType(ScalarType.real_single_type(), [10])
    iarrtype = ArrayType(ScalarType.integer_single_type(), [5])
    sym1 = DataSymbol("tmp1", arrtype)
    sym2 = DataSymbol("tmp2", arrtype)
    ref1 = Reference(sym1)
    ref2 = Reference(sym2)
    oper = BinaryOperation.Operator.ADD
    # Addition of two arrays.
    binaryoperation = BinaryOperation.create(oper, ref1, ref2)
    dtype = binaryoperation.datatype
    assert isinstance(dtype, ArrayType)
    assert dtype == arrtype
    # Add one element of an array to all elements of another array.
    aref1 = ArrayReference.create(
        sym1, [Literal("2", ScalarType.integer_single_type())])
    binop2 = BinaryOperation.create(oper, ref1.copy(), aref1)
    dtype2 = binop2.datatype
    assert isinstance(dtype2, ArrayType)
    assert dtype2 == arrtype
    # Add two elements of an array together.
    binop3 = BinaryOperation.create(oper, aref1.copy(), aref1.copy())
    dtype3 = binop3.datatype
    assert dtype3 == ScalarType.real_single_type()
    # Add a scalar integer to all elements of a real array.
    binop4 = BinaryOperation.create(
        oper, ref1.copy(),
        Literal("3", ScalarType.integer_single_type()))
    assert binop4.datatype == arrtype
    # Add a real scalar to all elements of an integer array.
    ref4 = Reference(DataSymbol("tmp4", iarrtype))
    ref5 = Reference(DataSymbol("tmp5", ScalarType.real_single_type()))
    binop5 = BinaryOperation.create(oper, ref4, ref5)
    dtype5 = binop5.datatype
    assert isinstance(dtype5, ArrayType)
    assert len(dtype5.shape) == 1
    assert dtype5.shape[0].lower.value == "1"
    assert dtype5.shape[0].upper.value == "5"
    assert dtype5.intrinsic == ScalarType.Intrinsic.REAL
    # Non-conforming shapes.
    arr2dtype = ArrayType(ScalarType.real_single_type(), [10, 5])
    ref6 = Reference(DataSymbol("tmp2d", arr2dtype))
    binop6 = BinaryOperation.create(oper, ref1.copy(), ref6)
    with pytest.raises(InternalError) as err:
        _ = binop6.datatype
    assert ("Binary operation 'tmp1 + tmp2d' has operands of different shape: "
            "'tmp1' has rank 1 and 'tmp2d' has rank 2" in str(err.value))
    # Create two operands where one has a defined integer shape and the other
    # uses a full range.
    ref6 = ArrayReference.create(sym2, [Range.create(
        Literal("1", ScalarType.integer_single_type()),
        Literal("5", ScalarType.integer_single_type()))])
    ref7 = ArrayReference.create(sym1, [Range.create(
        Literal("1", ScalarType.integer_single_type()),
        IntrinsicCall.create(
            IntrinsicCall.Intrinsic.SIZE,
            [Reference(sym2)])
        )])
    # Test that we choose the option that has a defined shape and not a size
    # intrinsic regardless of argument order.
    binop7 = BinaryOperation.create(oper, ref7.copy(), ref6.copy())
    dtype6 = binop7.datatype
    assert dtype6.shape[0].lower.value == "1"
    assert dtype6.shape[0].upper.debug_string() == "5"
    binop8 = BinaryOperation.create(oper, ref6.copy(), ref7.copy())
    dtype7 = binop8.datatype
    assert dtype7.shape[0].lower.value == "1"
    assert dtype7.shape[0].upper.debug_string() == "5"


def test_binaryop_array_section_datatype():
    '''Test the datatype property of BinaryOperation when the operands are
    array sections.'''
    arrtype = ArrayType(ScalarType.real_single_type(), [10])
    iarrtype = ArrayType(ScalarType.integer_single_type(), [10, 5])
    ref1 = ArrayReference.create(
        DataSymbol("tmp1", arrtype),
        [Range.create(Literal("2", ScalarType.integer_single_type()),
                      Literal("3", ScalarType.integer_single_type()))])
    ref2 = ArrayReference.create(
        DataSymbol("tmp2", arrtype),
        [Range.create(Literal("9", ScalarType.integer_single_type()),
                      Literal("10", ScalarType.integer_single_type()))])
    oper = BinaryOperation.Operator.ADD
    # Addition of two array sections.
    binaryoperation = BinaryOperation.create(oper, ref1, ref2)
    dtype1 = binaryoperation.datatype
    assert len(dtype1.shape) == 1
    assert dtype1.shape[0].lower.value == "1"
    assert dtype1.shape[0].upper.debug_string() == "3 - 2 + 1"
    # Repeat but for a non-contiguous 1D section of a rank 2, integer array.
    ref3 = ArrayReference.create(
        DataSymbol("tmp3", iarrtype),
        [Literal("2", ScalarType.integer_single_type()),
         Range.create(Literal("4", ScalarType.integer_single_type()),
                      Literal("5", ScalarType.integer_single_type()))])
    binop3 = BinaryOperation.create(oper, ref1.copy(), ref3.copy())
    dtype3 = binop3.datatype
    assert dtype3.intrinsic == ScalarType.real_single_type().intrinsic
    assert len(dtype3.shape) == 1
    assert dtype3.shape[0].lower.value == "1"
    assert dtype3.shape[0].upper.debug_string() == "3 - 2 + 1"


def test_binaryop_datatype_recursion():
    '''Test the datatype property of BinaryOperation when the operands are
    themselves BinaryOperations.'''
    iarrtype = ArrayType(ScalarType.integer_single_type(), [10, 5])
    ref1 = ArrayReference.create(
        DataSymbol("tmp1", iarrtype),
        [Range.create(Literal("2", ScalarType.integer_single_type()),
                      Literal("3", ScalarType.integer_single_type())),
         Literal("3", ScalarType.integer_single_type())])
    ref2 = ArrayReference.create(
        DataSymbol("tmp2", iarrtype),
        [Literal("2", ScalarType.integer_single_type()),
         Range.create(Literal("4", ScalarType.integer_single_type()),
                      Literal("5", ScalarType.integer_single_type()))])
    ref3 = Reference(DataSymbol("tmp3", ScalarType.real_single_type()))
    oper = BinaryOperation.Operator.SUB
    binop1 = BinaryOperation.create(oper, ref2, ref3)
    # Create tmp1(2:3) - (tmp2(4:5) - tmp3)
    binop2 = BinaryOperation.create(oper, ref1, binop1)
    dtype1 = binop2.datatype
    assert isinstance(dtype1, ArrayType)
    # Since tmp3 is real, the result should be real.
    assert dtype1.intrinsic == ScalarType.real_single_type().intrinsic
    assert len(dtype1.shape) == 1
    assert dtype1.shape[0].lower.value == "1"
    assert dtype1.shape[0].upper.debug_string() == "3 - 2 + 1"


def test_binaryop_structure_datatype():
    '''
    Test the BinaryOperation datatype works when one or both arguments involve
    structure types.

    '''
    arrtype = ArrayType(ScalarType.real_single_type(), [10, 5])
    stype = StructureType.create(
        [
            StructureType.ComponentType(
                "nx",
                ScalarType.integer_single_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "data", arrtype, Symbol.Visibility.PUBLIC, None
            ),
        ]
    )
    sym1 = DataSymbol("field", stype)
    ref1 = StructureReference.create(sym1, ["nx"])
    oper = BinaryOperation.Operator.SUB
    # field%nx - 2.0
    binop1 = BinaryOperation.create(
        oper,
        ref1, Literal("2.0", ScalarType.real_single_type()))
    dtype1 = binop1.datatype
    assert dtype1 == ScalarType.real_single_type()
    ref2 = StructureReference.create(sym1, ["data"])
    # field%nx - field%data
    binop2 = BinaryOperation.create(oper, ref1.copy(), ref2)
    dtype2 = binop2.datatype
    assert isinstance(dtype2, ArrayType)
    assert len(dtype2.shape) == 2
    assert dtype2.shape == arrtype.shape
    assert dtype2.intrinsic == ScalarType.real_single_type().intrinsic


def test_binaryop_unresolved_datatype():
    '''
    Test that the BinaryOperation datatype always returns UnresolvedType if
    either (or both) operand(s) is of UnresolvedType.

    '''
    wind = Reference(DataSymbol("wind", UnresolvedType()))
    sea = Reference(DataSymbol("sea", ScalarType.integer_single_type()))
    oper = BinaryOperation.Operator.ADD
    binop1 = BinaryOperation.create(oper, wind, sea)
    assert isinstance(binop1.datatype, UnresolvedType)
    binop2 = BinaryOperation.create(oper, sea.copy(), wind.copy())
    assert isinstance(binop2.datatype, UnresolvedType)
    binop3 = BinaryOperation.create(oper, wind.copy(), wind.copy())
    assert isinstance(binop3.datatype, UnresolvedType)
    # An Array of UnresolvedType.
    arrtype = ArrayType(UnresolvedType(), [10])
    air = Reference(DataSymbol("air", arrtype))
    binop4 = BinaryOperation.create(oper, air, sea.copy())
    assert isinstance(binop4.datatype, UnresolvedType)


@pytest.mark.parametrize("operator", [BinaryOperation.Operator.ADD,
                                      BinaryOperation.Operator.EQ])
@pytest.mark.parametrize("is_array", [False, True])
@pytest.mark.parametrize("resolved", [False, True])
def test_binaryop_derived_datatype(operator, is_array, resolved):
    '''Derived-type operands cannot determine an overloaded operator's type.

    This applies to scalars and arrays, even when the type definition is
    available, and regardless of which operand has the derived type.
    '''
    dtype = DataTypeSymbol("my_type", StructureType() if resolved
                           else UnresolvedType())
    if is_array:
        dtype = ArrayType(dtype, [10])
    derived = Reference(DataSymbol("derived", dtype))
    intrinsic = Reference(DataSymbol("intrinsic", ScalarType.real_type()))
    for lhs, rhs in [(derived, intrinsic), (intrinsic, derived),
                     (derived, derived)]:
        operation = BinaryOperation.create(operator, lhs.copy(), rhs.copy())
        assert isinstance(operation.datatype, UnresolvedType)
        # An unresolved inner operation also makes the outer type unresolved.
        outer = BinaryOperation.create(BinaryOperation.Operator.ADD,
                                       intrinsic.copy(), operation)
        assert isinstance(outer.datatype, UnresolvedType)


def test_binaryop_partial_datatype():
    '''
    Test the BinaryOperation datatype works when one or both arguments only
    have partial type information.

    '''
    iarrtype = ArrayType(ScalarType.integer_single_type(), [10, 5])
    utype = UnsupportedFortranType(
                "integer, dimension(10,5), pointer :: ref1",
                partial_datatype=iarrtype)
    ref1 = Reference(DataSymbol("ref1", utype))
    ref2 = Reference(DataSymbol("ref2", ScalarType.real_single_type()))
    oper = BinaryOperation.Operator.MUL
    binop1 = BinaryOperation.create(oper, ref1, ref2)
    dtype1 = binop1.datatype
    assert isinstance(dtype1, ArrayType)
    assert dtype1.intrinsic == ScalarType.real_single_type().intrinsic
    # Create a second Symbol of UnsupportedFortranType.
    arrtype3 = ArrayType(ScalarType.real_single_type(), [10, 10])
    utype3 = UnsupportedFortranType(
                "real, dimension(10,10), pointer :: ref3",
                partial_datatype=arrtype3)
    # We are unable to determine the type of a Reference to a
    # subsection of an array of UnsupportedType (since that would require
    # updating the original UnsupportedType with a new shape).
    ref3 = ArrayReference.create(
        DataSymbol("ref3", utype3),
        [":", Range.create(Literal("5", ScalarType.integer_single_type()),
                           Literal("10", ScalarType.integer_single_type()))])
    # Create ref1(:,:) * ref3(:,5:10)
    binop3 = BinaryOperation.create(oper, ref1.copy(), ref3)
    dtype3 = binop3.datatype
    assert isinstance(dtype3, UnresolvedType)
    # However, if a subsection is not involved then we are OK.
    arrtype4 = ArrayType(ScalarType.real_single_type(), [10, 5])
    utype4 = UnsupportedFortranType(
                "real, dimension(10,5), pointer :: ref3",
                partial_datatype=arrtype4)
    ref4 = Reference(DataSymbol("ref4", utype4))
    binop4 = BinaryOperation.create(oper, ref1.copy(), ref4)
    dtype4 = binop4.datatype
    assert len(dtype4.shape) == 2
    assert dtype4.shape[0].lower.value == "1"
    assert dtype4.shape[0].upper.value == "10"
    assert dtype4.shape[1].lower.value == "1"
    assert dtype4.shape[1].upper.value == "5"
    assert dtype4.intrinsic == ScalarType.real_single_type().intrinsic
    # A reference to an array of UnsupportedType but with partial type info.
    utype5 = UnsupportedFortranType(
        "real, pointer :: ref5",
        partial_datatype=ScalarType.real_single_type())
    arrtype5 = ArrayType(utype5, [8])
    ref5 = Reference(DataSymbol("ref5", arrtype5))
    binop5 = BinaryOperation.create(oper, ref2.copy(), ref5)
    dtype5 = binop5.datatype
    assert isinstance(dtype5, ArrayType)
    assert dtype5.intrinsic == ScalarType.real_single_type().intrinsic
    assert len(dtype5.shape) == 1
    # Reference to an array of UnsupportedType without partial type information
    utype6 = UnsupportedFortranType("real, dimension(10,5), pointer :: ref6")
    arrtype6 = ArrayType(utype6, [10, 5])
    ref6 = Reference(DataSymbol("ref6", arrtype6))
    binop6 = BinaryOperation.create(oper, ref4.copy(), ref6)
    dtype6 = binop6.datatype
    assert isinstance(dtype6, UnresolvedType)


def test_binaryoperation_intrinsic_fn_datatype():
    '''
    Check that we can get the datatype of an operation involving the result
    of an intrinsic function.

    '''
    arrtype = ArrayType(ScalarType.real_single_type(), [10, 5])
    aref = Reference(DataSymbol("array", arrtype))
    arg1 = IntrinsicCall.create(IntrinsicCall.Intrinsic.MAXVAL, [aref])
    arg2 = Reference(DataSymbol("scalar", ScalarType.integer_single_type()))
    oper = BinaryOperation.Operator.ADD
    binop = BinaryOperation.create(oper, arg1, arg2)
    assert isinstance(binop.datatype, ScalarType)
    assert binop.datatype == ScalarType.real_single_type()


def test_datatype_overloaded_operator(fortran_reader):
    '''An overloaded derived-type expression has an unresolved result type.

    An imported derived type has a DataTypeSymbol, even when operator(+) is
    also imported. Accessing the expression's datatype must not assume that
    this has an intrinsic type.
    '''
    psyir = fortran_reader.psyir_from_source('''
        subroutine example(b, c, d)
          use types_mod, only: my_type, operator(+)
          implicit none
          type(my_type), intent(out) :: b
          type(my_type), intent(in) :: c, d
          b = c + d
        end subroutine example
    ''')
    rhs = psyir.walk(Assignment)[0].rhs
    assert isinstance(rhs, DataNode)
    assert isinstance(rhs, BinaryOperation)
    assert isinstance(rhs.children[0].datatype, DataTypeSymbol)

    assert isinstance(rhs.datatype, UnresolvedType)


# Test UnaryOperation class
def test_unaryoperation_initialization():
    ''' Check the initialization method of the UnaryOperation class works
    as expected.'''

    with pytest.raises(TypeError) as err:
        _ = UnaryOperation("not an operator")
    assert "UnaryOperation operator argument must be of type " \
           "UnaryOperation.Operator but found" in str(err.value)
    uop = UnaryOperation(UnaryOperation.Operator.MINUS)
    assert uop._operator is UnaryOperation.Operator.MINUS


@pytest.mark.parametrize("operator_name", ['MINUS', 'PLUS', 'NOT'])
def test_unaryoperation_operator(operator_name):
    '''Test that the operator property returns the unaryoperator in the
    unaryoperation.

    '''
    operator = getattr(UnaryOperation.Operator, operator_name)
    unary_operation = UnaryOperation(operator)
    assert unary_operation.operator == operator


def test_unaryoperation_node_str():
    ''' Check the view method of the UnaryOperation class.'''
    ref1 = Reference(DataSymbol("a", ScalarType.real_single_type()))
    unary_operation = UnaryOperation.create(UnaryOperation.Operator.MINUS,
                                            ref1)
    coloredtext = colored("UnaryOperation", UnaryOperation._colour)
    assert coloredtext+"[operator:'MINUS']" in unary_operation.node_str()


def test_unaryoperation_can_be_printed():
    '''Test that a UnaryOperation instance can always be printed (i.e. is
    initialised fully)'''
    unary_operation = UnaryOperation(UnaryOperation.Operator.MINUS)
    assert "UnaryOperation[operator:'MINUS']" in str(unary_operation)
    op1 = Literal("1", ScalarType.integer_single_type())
    unary_operation.addchild(op1)
    # Check the node children are also printed
    assert ("Literal[value:'1', Scalar<INTEGER, SINGLE>]"
            in str(unary_operation))


def test_unaryoperation_create():
    '''Test that the create method in the UnaryOperation class correctly
    creates a UnaryOperation instance.

    '''
    child = Reference(DataSymbol("tmp", ScalarType.real_single_type()))
    oper = UnaryOperation.Operator.MINUS
    unaryoperation = UnaryOperation.create(oper, child)
    check_links(unaryoperation, [child])
    result = FortranWriter().unaryoperation_node(unaryoperation)
    assert result == "-tmp"


def test_unaryoperation_create_invalid4():
    '''Test that the create method in a UnaryOperation class raises the
    expected exception if the provided argument is a tuple with the
    wrong number of arguments.

    '''
    # oper not a UnaryOperator.Operator.
    with pytest.raises(GenerationError) as excinfo:
        _ = UnaryOperation.create(
            "invalid",
            Reference(DataSymbol("tmp", ScalarType.real_single_type())))
    assert ("operator argument in create method of UnaryOperation class "
            "should be a PSyIR UnaryOperation Operator but found 'str'."
            in str(excinfo.value))


def test_unaryoperation_children_validation():
    '''Test that children added to unaryOperation are validated.
    UnaryOperations accept just 1 DataNode as child.

    '''
    operation = UnaryOperation(UnaryOperation.Operator.MINUS)
    literal1 = Literal("1", ScalarType.integer_single_type())
    literal2 = Literal("2", ScalarType.integer_single_type())
    statement = Return()

    # Statements are not valid
    with pytest.raises(GenerationError) as excinfo:
        operation.addchild(statement)
    assert ("Item 'Return' can't be child 0 of 'UnaryOperation'. The valid "
            "format is: 'DataNode'.") in str(excinfo.value)

    # First DataNodes is valid, but not subsequent ones
    operation.addchild(literal1)
    with pytest.raises(GenerationError) as excinfo:
        operation.addchild(literal2)
    assert ("Item 'Literal' can't be child 1 of 'UnaryOperation'. The valid "
            "format is: 'DataNode'.") in str(excinfo.value)


def test_unaryop_datatype():
    '''
    Test the datatype property of UnaryOperation.
    '''
    # Numerical, scalar operation
    oper = UnaryOperation.Operator.MINUS
    uop = UnaryOperation.create(oper,
                                Literal("1", ScalarType.integer_single_type()))
    assert uop.datatype == ScalarType.integer_single_type()
    # Numerical, array operation
    ntype = ArrayType(ScalarType.real_double_type(), [20])
    nsym = DataSymbol("var", ntype)
    uop1 = UnaryOperation.create(oper, Reference(nsym))
    dtype = uop1.datatype
    assert dtype == ntype
    # Logical operation
    oper = UnaryOperation.Operator.NOT
    uop2 = UnaryOperation.create(oper,
                                 Literal("true", ScalarType.boolean_type()))
    assert uop2.datatype == ScalarType.boolean_type()
    # With logical array argument
    atype = ArrayType(ScalarType.boolean_type(), [10, 10])
    asym = DataSymbol("mask", atype)
    uop3 = UnaryOperation.create(oper, Reference(asym))
    dtype = uop3.datatype
    assert isinstance(dtype, ArrayType)
    assert dtype == atype
    assert dtype.intrinsic == ScalarType.Intrinsic.BOOLEAN


def test_unaryop_operand():
    '''
    Test the operand property of UnaryOperation.
    '''
    oper = UnaryOperation.Operator.MINUS
    node = Literal("1", ScalarType.integer_single_type())
    uop = UnaryOperation.create(oper, node)
    assert uop.operand is node


def test_operations_can_be_copied():
    ''' Test that an operation can be copied. '''

    operands = [Reference(DataSymbol("tmp1", ScalarType.real_single_type())),
                Reference(DataSymbol("tmp2", ScalarType.real_single_type()))]
    operation = BinaryOperation.create(BinaryOperation.Operator.ADD, *operands)

    operation1 = operation.copy()
    assert isinstance(operation1, BinaryOperation)
    assert operation1 is not operation
    assert operation1.operator is BinaryOperation.Operator.ADD
    assert operation1.children[0].symbol.name == "tmp1"
    assert operation1.children[0] is not operands[0]
    assert operation1.children[0].parent is operation1
    assert operation1.children[1].symbol.name == "tmp2"
    assert operation1.children[1] is not operands[1]
    assert operation1.children[1].parent is operation1
    assert len(operation1.children) == 2
    assert len(operation.children) == 2

    # Modifying the new operation does not affect the original
    operation1._operator = BinaryOperation.Operator.MUL
    operation1.children.pop()
    assert len(operation1.children) == 1
    assert len(operation.children) == 2
    assert operation1.operator is BinaryOperation.Operator.MUL
    assert operation.operator is BinaryOperation.Operator.ADD


def test_operation_equality():
    ''' Test the __eq__ method of Operation'''
    tmp1 = DataSymbol("tmp1", ScalarType.real_single_type())
    tmp2 = DataSymbol("tmp2", ScalarType.real_single_type())
    lhs = Reference(tmp1)
    rhs = Reference(tmp2)
    oper = BinaryOperation.Operator.ADD
    binaryoperation1 = BinaryOperation.create(oper, lhs, rhs)

    oper = BinaryOperation.Operator.ADD
    binaryoperation2 = BinaryOperation.create(oper, lhs.copy(), rhs.copy())

    assert binaryoperation1 == binaryoperation2

    # change the operator
    binaryoperation2._operator = BinaryOperation.Operator.SUB
    assert binaryoperation1 != binaryoperation2
