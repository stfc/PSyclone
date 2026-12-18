# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2020-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Perform py.test tests on the psyclone.psyir.symbols.datatype module. '''

import pytest

from psyclone.errors import InternalError
from psyclone.psyir.nodes import (
    BinaryOperation,
    Container,
    KernelSchedule,
    Literal,
    Reference,
    Routine,
)
from psyclone.psyir.symbols import (
    ArrayType,
    DataSymbol,
    DataType,
    DataTypeSymbol,
    NoType,
    ScalarType,
    StructureType,
    Symbol,
    SymbolTable,
    UnresolvedType,
    UnsupportedFortranType,
)

# Abstract DataType class

def test_datatype():
    '''Test that the DataType class can't be created.'''
    # pylint: disable=abstract-class-instantiated
    with pytest.raises(TypeError) as excinfo:
        _ = DataType()
    msg = str(excinfo.value)
    # Python >= 3.12 tweaks the error message to mention the lack of an
    # implementation and to quote the method name. We split the check to
    # accommodate for this.
    assert "Can't instantiate abstract class DataType with" in msg
    assert "abstract method" in msg
    assert "__str__" in msg


# UnresolvedType class

def test_unresolvedtype():
    '''Test that the UnresolvedType class can be created successfully.'''
    assert isinstance(UnresolvedType(), UnresolvedType)


def test_unresolvedtype_str():
    '''Test that the UnresolvedType class str method works as expected.'''
    data_type = UnresolvedType()
    assert str(data_type) == "UnresolvedType"


def test_unresolvedtype_is_allocatable():
    '''Test that the UnresolvedType class' is_allocatable property works.'''
    data_type = UnresolvedType()
    assert data_type.is_allocatable is None


def test_unresolvedtype_eq():
    '''Test the equality operator of UnresolvedType.'''
    data_type1 = UnresolvedType()
    assert data_type1 == UnresolvedType()
    assert data_type1 != NoType()


def test_unresolvedtype_copy():
    '''Test the copy() method of UnresolvedType (which is just inherited
    from DataType).'''
    dtype1 = UnresolvedType()
    dtype2 = dtype1.copy()
    assert isinstance(dtype2, UnresolvedType)
    assert dtype2 is not dtype1


# NoType class

def test_notype():
    ''' Check that the NoType class can be instantiated successfully and
    that its str method works as expected. '''
    data_type = NoType()
    assert isinstance(data_type, NoType)
    assert str(data_type) == "NoType"


def test_notype_is_allocatable():
    ''' Check that the NoType class is not allocatable'''
    data_type = NoType()
    assert isinstance(data_type, NoType)
    assert data_type.is_allocatable is False


def test_notype_eq():
    '''Test the equality operator of NoType.'''
    notype1 = NoType()
    assert notype1 == NoType()
    assert notype1 != UnresolvedType()
    assert notype1 != ScalarType(ScalarType.Intrinsic.INTEGER,
                                 ScalarType.Precision.SINGLE)


# ScalarType class

@pytest.mark.parametrize("precision", [ScalarType.Precision.SINGLE,
                                       ScalarType.Precision.DOUBLE,
                                       ScalarType.Precision.UNDEFINED])
@pytest.mark.parametrize("intrinsic", [ScalarType.Intrinsic.INTEGER,
                                       ScalarType.Intrinsic.REAL,
                                       ScalarType.Intrinsic.COMPLEX,
                                       ScalarType.Intrinsic.BOOLEAN,
                                       ScalarType.Intrinsic.CHARACTER])
def test_scalartype_enum_precision(intrinsic, precision):
    '''Test that the ScalarType class can be created successfully for all
    supported ScalarType intrinsics and all supported enumerated precisions.
    Also test that two such types are equal, and that is_allocatable
    works as expected.

    '''
    scalar_type = ScalarType(intrinsic, precision)
    assert isinstance(scalar_type, ScalarType)
    assert scalar_type.intrinsic == intrinsic
    assert scalar_type.precision == precision
    scalar_type2 = ScalarType(intrinsic, precision)
    assert scalar_type == scalar_type2
    assert scalar_type.is_allocatable is False


@pytest.mark.parametrize("attribute",
                         [ScalarType.Precision.DOUBLE,
                          ScalarType.Intrinsic.BOOLEAN,
                          ScalarType.CharLengthParameter.DEFERRED])
def test_scalartypeattribute(attribute):
    '''
    Test the debug_string() and copy() methods provided by ScalarTypeAttribute.
    '''
    assert attribute.copy() == attribute
    assert attribute.debug_string() == attribute.name


@pytest.mark.parametrize("precision", [1, 8, 16])
@pytest.mark.parametrize("intrinsic", [ScalarType.Intrinsic.INTEGER,
                                       ScalarType.Intrinsic.REAL,
                                       ScalarType.Intrinsic.COMPLEX,
                                       ScalarType.Intrinsic.BOOLEAN,
                                       ScalarType.Intrinsic.CHARACTER])
def test_scalartype_int_precision(intrinsic, precision):
    '''Test that the ScalarType class can be created successfully for all
    supported ScalarType intrinsics and a set of valid integer precisions.
    Also test that two such types are equal.

    '''
    scalar_type = ScalarType(intrinsic, precision)
    assert isinstance(scalar_type, ScalarType)
    assert scalar_type.intrinsic == intrinsic
    assert scalar_type.precision == precision
    scalar_type2 = ScalarType(intrinsic, precision)
    assert scalar_type == scalar_type2


@pytest.mark.parametrize("intrinsic", [ScalarType.Intrinsic.INTEGER,
                                       ScalarType.Intrinsic.REAL,
                                       ScalarType.Intrinsic.COMPLEX,
                                       ScalarType.Intrinsic.BOOLEAN,
                                       ScalarType.Intrinsic.CHARACTER])
def test_scalartype_datasymbol_precision(intrinsic):
    '''Test that the ScalarType class can be created successfully for all
    supported ScalarType intrinsics and the precision specified by another
    symbol. Also test that two such types are equal.

    '''
    # Create an r_def precision symbol with a constant value of 8
    data_type = ScalarType(ScalarType.Intrinsic.INTEGER,
                           ScalarType.Precision.UNDEFINED)
    precision_symbol = DataSymbol("r_def", data_type, is_constant=True,
                                  initial_value=8)
    # Set the precision of our ScalarType to be the precision symbol
    scalar_type = ScalarType(intrinsic, Reference(precision_symbol))
    assert isinstance(scalar_type, ScalarType)
    assert scalar_type.intrinsic == intrinsic
    assert scalar_type.precision.symbol is precision_symbol
    scalar_type2 = ScalarType(intrinsic, Reference(precision_symbol))
    assert scalar_type == scalar_type2


def test_scalartype_character_length():
    '''
    Test the length getter and setter of ScalarType.
    '''
    data_type = ScalarType(ScalarType.Intrinsic.CHARACTER,
                           ScalarType.Precision.UNDEFINED,
                           length=Literal("5", ScalarType.integer_type()))
    assert data_type.length.value == "5"
    data_type.length = Reference(Symbol("MAX_LEN"))
    assert data_type.length.symbol.name == "MAX_LEN"
    data_type.length = ScalarType.CharLengthParameter.DEFERRED
    assert data_type.length == ScalarType.CharLengthParameter.DEFERRED
    assert data_type.length.debug_string() == "DEFERRED"

    with pytest.raises(ValueError) as err:
        data_type.length = -1
    assert ("specified using an int then it must be >= 0 but got: -1"
            in str(err.value))
    with pytest.raises(TypeError) as err:
        data_type.length = "yes"
    assert ("must be a non-negative int, ScalarType.CharLengthParameter or "
            "DataNode but got 'str'" in str(err.value))

    # Now test with a non-character type.
    non_char = ScalarType.integer_type()
    # The getter raises an error.
    with pytest.raises(TypeError) as err:
        _ = non_char.length
    assert ("ScalarType of intrinsic type 'Intrinsic.INTEGER' does not have "
            "the 'length' property" in str(err.value))
    # The setter does permit a value of None.
    non_char.length = None
    # The setter rejects a value that is not None.
    with pytest.raises(TypeError) as err:
        non_char.length = 10
    assert ("character type support the length property but length '10' was "
            "supplied to an intrinsic type of 'Intrinsic.INTEGER'"
            in str(err.value))


def test_scalartype_equal():
    '''
    Check that ScalarType instances with different precision or intrinsic type
    are recognised as being different. Also check that an ArrayType is !=
    to a ScalarType.

    '''
    intrinsic = ScalarType.Intrinsic.INTEGER
    data_type = ScalarType(ScalarType.Intrinsic.INTEGER,
                           ScalarType.Precision.UNDEFINED)
    precision_symbol = DataSymbol("r_def", data_type, is_constant=True,
                                  initial_value=8)
    # Set the precision of our ScalarType to be the precision symbol
    scalar_type = ScalarType(intrinsic, Reference(precision_symbol))

    # Equivalent precision symbol and intrinsic type will be equal
    scalar_type2 = ScalarType(intrinsic, Reference(precision_symbol.copy()))
    assert scalar_type == scalar_type2

    # Every other difference will make it not equal:
    # Same precision symbol but different intrinsic type
    scalar_type2 = ScalarType(ScalarType.Intrinsic.REAL,
                              Reference(precision_symbol))
    assert scalar_type2 != scalar_type
    # Same intrinsic type but different precision specified as an integer
    scalar_type3 = ScalarType(intrinsic, 8)
    assert scalar_type3 != scalar_type
    # Same intrinsic type but different precision
    scalar_type4 = ScalarType(intrinsic, ScalarType.Precision.SINGLE)
    assert scalar_type4 != scalar_type
    # A ScalarType is not equal to an ArrayType
    atype = ArrayType(scalar_type4, [10])
    assert scalar_type4 != atype


def test_scalartype_invalid_intrinsic_type():
    '''Test that the ScalarType class raises an exception when an invalid
    intrinsic type is provided.

    '''
    with pytest.raises(TypeError) as excinfo:
        _ = ScalarType(None, None)
    assert ("ScalarType expected 'intrinsic' argument to be of type "
            "ScalarType.Intrinsic but found 'NoneType'." in str(excinfo.value))


def test_scalartype_invalid_precision_type():
    '''Test that the ScalarType class raises an exception when an invalid
    precision type is provided.

    '''
    with pytest.raises(TypeError) as excinfo:
        _ = ScalarType(ScalarType.Intrinsic.INTEGER, None)
    assert ("ScalarType expected 'precision' argument to be of type "
            "DataNode, int or ScalarType.Precision, "
            "but found 'NoneType'." in str(excinfo.value))


def test_scalartype_invalid_precision_int_value():
    '''Test that the ScalarType class raises an exception when an invalid
    integer precision value is provided.

    '''
    with pytest.raises(ValueError) as excinfo:
        _ = ScalarType(ScalarType.Intrinsic.INTEGER, 0)
    assert ("The precision of a DataSymbol when specified as an integer "
            "number of bytes must be > 0 but found '0'."
            in str(excinfo.value))


def test_scalartype_invalid_precision_datasymbol():
    '''Test that the ScalarType class raises an exception when an invalid
    precision symbol is provided (it must be a scalar integer or
    Unresolved).

    '''
    # Create an r_def precision symbol with a constant value of 8
    data_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    precision_symbol = DataSymbol("r_def", data_type)
    with pytest.raises(ValueError) as excinfo:
        _ = ScalarType(ScalarType.Intrinsic.REAL, Reference(precision_symbol))
    assert ("A DataNode representing the precision of another DataSymbol "
            "must be of either 'unresolved' or scalar, integer type but got: "
            "ScalarType with datatype Scalar<REAL, 4>" in str(excinfo.value))


def test_scalartype_str():
    '''Test that the ScalarType class str method works as expected.'''
    data_type = ScalarType(ScalarType.Intrinsic.BOOLEAN,
                           ScalarType.Precision.UNDEFINED)
    assert str(data_type) == "Scalar<BOOLEAN, UNDEFINED>"
    str_type = ScalarType(ScalarType.Intrinsic.CHARACTER,
                          ScalarType.Precision.UNDEFINED,
                          4)
    assert str(str_type) == (
        "Scalar<CHARACTER, UNDEFINED, "
        "len:Literal[value:'4', Scalar<INTEGER, UNDEFINED>]>")


def test_scalartype_immutable():
    '''Test that the scalartype attributes can't be modified'''
    data_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    with pytest.raises(AttributeError):
        data_type.intrinsic = ScalarType.Intrinsic.INTEGER
    with pytest.raises(AttributeError):
        data_type.precision = 8


def test_scalartype_replace_symbols():
    '''Test that the replace_symbols_using method updates any symbol referred
    to by a ScalarType.

    '''
    stype = ScalarType(ScalarType.Intrinsic.BOOLEAN,
                       ScalarType.Precision.UNDEFINED)
    table = SymbolTable()
    stype.replace_symbols_using(table)
    # No Symbol so there should be no change to the object.
    assert stype == ScalarType(ScalarType.Intrinsic.BOOLEAN,
                               ScalarType.Precision.UNDEFINED)
    rdef = DataSymbol("rdef", ScalarType.integer_type())
    stype2 = ScalarType(ScalarType.Intrinsic.INTEGER,
                        Reference(rdef))
    # Symbol with name 'rdef' is not in the supplied table so no change.
    stype2.replace_symbols_using(table)
    assert stype2.precision.symbol is rdef
    # Add a symbol with that name to the table and repeat.
    rdef2 = DataSymbol("rdef", ScalarType.integer_type())
    table.add(rdef2)
    stype2.replace_symbols_using(table)
    # Precision symbol should have been updated.
    assert stype2.precision.symbol is rdef2
    # Repeat but for a Symbol used to define the length of a character string
    chartype = ScalarType(ScalarType.Intrinsic.CHARACTER,
                          ScalarType.Precision.UNDEFINED,
                          Reference(rdef))
    chartype.replace_symbols_using(table)
    assert chartype.length.symbol is rdef2


def test_scalartype_get_all_accessed_symbols():
    '''Test for the ScalarType.get_all_accessed_symbols() method.'''
    rdef = DataSymbol("rdef", ScalarType.integer_type())
    stype2 = ScalarType(ScalarType.Intrinsic.INTEGER,
                        Reference(rdef))
    dependent_symbols = stype2.get_all_accessed_symbols()
    assert rdef in dependent_symbols
    chartype = ScalarType(ScalarType.Intrinsic.CHARACTER,
                          ScalarType.Precision.UNDEFINED,
                          Reference(rdef))
    dependent_symbols2 = chartype.get_all_accessed_symbols()
    assert rdef in dependent_symbols2


def test_scalartype_copy():
    '''Test for the ScalarType.copy() method.'''
    stype2 = ScalarType(ScalarType.Intrinsic.INTEGER,
                        ScalarType.Precision.UNDEFINED)
    rcopy = stype2.copy()
    # Basic case, everything is just equivalent.
    assert rcopy.intrinsic == stype2.intrinsic
    assert rcopy.precision == stype2.precision

    rdef = DataSymbol("rdef", ScalarType.integer_type())
    precis = Reference(rdef)
    stype2 = ScalarType(ScalarType.Intrinsic.INTEGER,
                        precis)
    rcopy = stype2.copy()

    # If the precision is a DataNode, then
    # precision and intrinsic should be equivalent, but
    # the precision should not be the same object (so we can
    # change the precision of one without affecting the precision
    # of the other).
    assert rcopy.intrinsic == stype2.intrinsic
    assert rcopy.precision == stype2.precision
    assert rcopy.precision is not stype2.precision

    # Repeat but with precision as an int.
    # TODO #3538 - once precision is always stored as a DataNode this separate
    # test won't be necessary.
    itype = ScalarType(ScalarType.Intrinsic.INTEGER, 4)
    icopy = itype.copy()
    assert icopy.precision == 4

    # Test a character type with a length.
    chartype = ScalarType(ScalarType.Intrinsic.CHARACTER,
                          ScalarType.Precision.UNDEFINED,
                          Reference(rdef))
    ccopy = chartype.copy()
    # Length expression has been copied.
    assert ccopy.length is not chartype.length
    # Referenced Symbol is unchanged.
    assert ccopy.length.symbol is rdef


# ArrayType class

def test_arraytype_extent():
    '''Test the ArrayType.Extent class. This is just an enum with a
    copy() method and an empty get_all_accessed_symbols() method. '''
    xtent = ArrayType.Extent.ATTRIBUTE
    ytent = xtent.copy()
    assert isinstance(ytent, ArrayType.Extent)
    assert not ytent.get_all_accessed_symbols()


def test_arraytype_arraybounds():
    '''
    Test the ArrayType.ArrayBounds class. This is a dataclass with
    type checking.
    '''
    two = Literal("2", ScalarType.integer_type())
    bounds = ArrayType.ArrayBounds(lower=two,
                                   upper=ArrayType.Extent.ATTRIBUTE)
    assert bounds.lower == two
    assert bounds.upper == ArrayType.Extent.ATTRIBUTE
    with pytest.raises(TypeError) as err:
        _ = ArrayType.ArrayBounds(lower=2,
                                  upper=ArrayType.Extent.ATTRIBUTE)
    assert ("The lower bound provided when constructing an ArrayBounds must "
            "be an instance of DataNode but got 'int'" in str(err.value))
    with pytest.raises(TypeError) as err:
        _ = ArrayType.ArrayBounds(lower=two,
                                  upper=ArrayType.Extent.DEFERRED)
    assert ("The upper bound provided when constructing an ArrayBounds must "
            "be either ArrayType.Extent.ATTRIBUTE or an instance of "
            "DataNode but got 'Extent'" in str(err.value))

    # Test the arraybounds copy functionality
    # The lower bound is a DataNode so is copied.
    # The upper bound is an extent so is the same object.
    bound2 = bounds.copy()
    assert bound2 is not bounds
    assert bound2.lower == bounds.lower
    assert bound2.lower is not bounds.lower
    assert bound2.upper == bounds.upper
    assert bound2.upper is bounds.upper


def test_arraytype_arraybounds_get_all_accessed_symbols():
    '''Test the ArrayBounds get_all_accessed_symbols() method.'''
    lower = DataSymbol("lower", ScalarType.integer_type())
    upper = DataSymbol("upper", ScalarType.integer_type())
    bounds = ArrayType.ArrayBounds(Reference(lower), Reference(upper))

    assert bounds.get_all_accessed_symbols() == {lower, upper}

    bounds = ArrayType.ArrayBounds(Reference(lower),
                                   ArrayType.Extent.ATTRIBUTE)
    assert bounds.get_all_accessed_symbols() == {lower}


def test_arraytype():
    '''Test that the ArrayType class __init__ works as expected. Test the
    different dimension datatypes that are supported.'''
    scalar_type = ScalarType(ScalarType.Intrinsic.INTEGER, 4)
    data_symbol = DataSymbol("var", scalar_type, is_constant=True,
                             initial_value=30)
    one = Literal("1", scalar_type)
    var_plus_1 = BinaryOperation.create(
        BinaryOperation.Operator.ADD, Reference(data_symbol), one)
    literal = Literal("20", scalar_type)
    array_type = ArrayType(
        scalar_type, [10, literal, var_plus_1, Reference(data_symbol),
                      (0, 10), (-1, var_plus_1.copy()),
                      (var_plus_1.copy(), var_plus_1.copy())])
    assert isinstance(array_type, ArrayType)
    assert len(array_type.shape) == 7
    # Provided as an int but stored as a Literal and given an explicit lower
    # bound of 1.
    shape0 = array_type.shape[0]
    assert isinstance(shape0, ArrayType.ArrayBounds)
    assert shape0.lower.value == "1"
    assert shape0.upper.value == "10"
    assert shape0.upper.datatype.intrinsic == ScalarType.Intrinsic.INTEGER
    assert shape0.upper.datatype.precision == ScalarType.Precision.UNDEFINED
    assert array_type.elemental_type == scalar_type
    # Provided and stored as a Literal (DataNode)
    assert array_type.shape[1].upper == literal
    # Provided and stored as an Operator (DataNode)
    assert array_type.shape[2].upper == var_plus_1
    # Provided and stored as a Reference to a DataSymbol
    assert isinstance(array_type.shape[3].upper, Reference)
    assert array_type.shape[3].upper.symbol is data_symbol
    assert isinstance(array_type.shape[4], ArrayType.ArrayBounds)
    assert array_type.shape[4].lower.value == "0"
    assert array_type.shape[4].upper.value == "10"
    # Provided as integer lower and PSyIR upper bound
    assert isinstance(array_type.shape[5], ArrayType.ArrayBounds)
    assert array_type.shape[5].lower.value == "-1"
    assert isinstance(array_type.shape[5].upper, BinaryOperation)
    # Provided as PSyIR lower and upper bounds
    assert isinstance(array_type.shape[6], ArrayType.ArrayBounds)
    assert isinstance(array_type.shape[6].lower, BinaryOperation)
    assert isinstance(array_type.shape[6].upper, BinaryOperation)
    # Provided and stored as a deferred extent
    array_type = ArrayType(
        scalar_type, [ArrayType.Extent.DEFERRED,
                      ArrayType.Extent.DEFERRED])
    assert array_type.shape[1] == ArrayType.Extent.DEFERRED
    assert array_type.is_allocatable
    # Provided as an attribute extent
    array_type = ArrayType(
        scalar_type, [ArrayType.Extent.ATTRIBUTE,
                      (2, ArrayType.Extent.ATTRIBUTE)])
    assert array_type.shape[1].upper == ArrayType.Extent.ATTRIBUTE
    assert array_type.is_allocatable is False


def test_arraytype_invalid_datatype():
    '''Test that the ArrayType class raises an exception when the datatype
    argument is the wrong type.

    '''
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(None, None)
    assert ("ArrayType expected 'elemental_type' argument to be of type "
            "DataType or DataTypeSymbol but found 'NoneType'."
            in str(excinfo.value))


def test_arraytype_datatypesymbol_only():
    ''' Test that we currently refuse to make an ArrayType with an intrinsic
    type of StructureType. (This limitation is the subject of #1031.) '''
    with pytest.raises(NotImplementedError) as err:
        _ = ArrayType(
            StructureType.create(
                [
                    StructureType.ComponentType(
                        "nx",
                        ScalarType.integer_type(),
                        Symbol.Visibility.PUBLIC,
                        None,
                    )
                ]
            ),
            [5],
        )
    assert ("When creating an array of structures, the type of those "
            "structures must be supplied as a DataTypeSymbol but got a "
            "StructureType instead." in str(err.value))


def test_arraytype_datatypesymbol():
    ''' Test that we can correctly create an ArrayType when the type of the
    elements is specified as a DataTypeSymbol. '''
    tsym = DataTypeSymbol("my_type", UnresolvedType())
    atype = ArrayType(tsym, [5])
    assert isinstance(atype, ArrayType)
    assert atype.elemental_type == tsym
    assert len(atype.shape) == 1
    assert atype.intrinsic is tsym
    assert atype.precision is None


def test_arraytype_unsupportedtype():
    '''Test that we can construct an ArrayType when the type of the elements
    is an UnsupportedType.'''
    utype = UnsupportedFortranType("integer, pointer :: var")
    atype = ArrayType(utype, [8])
    assert isinstance(atype, ArrayType)
    assert atype.elemental_type is utype
    assert atype.precision is None
    assert utype.declaration == "integer, pointer :: var"
    # Since no partial datatype is provided, these return None
    assert utype.partial_datatype is None
    assert utype.intrinsic is None
    # Test the allocatable flag
    assert utype.is_allocatable is None


def test_arraytype_invalid_shape():
    '''Test that the ArrayType class raises an exception when the shape
    argument is the wrong type.

    '''
    scalar_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, None)
    assert ("ArrayType 'shape' must be of type list but "
            "found 'NoneType'." in str(excinfo.value))


def test_arraytype_invalid_shape_dimension_1():
    '''Test that the ArrayType class raises an exception when one of the
    dimensions of the shape list argument is a datasymbol but is not a
    scalar integer.

    '''
    scalar_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    symbol = DataSymbol("fred", scalar_type, is_constant=True,
                        initial_value=3.0)
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [Reference(symbol)])
    assert (
        "If a DataSymbol is referenced in a dimension declaration then it "
        "should be an integer or of UnsupportedType or UnresolvedType, but "
        "'fred' is a 'Scalar<REAL, 4>'." in str(excinfo.value))


def test_arraytype_invalid_shape_dimension_2():
    '''Test that the ArrayType class raises an exception when one of the
    dimensions of the shape list argument is not a datasymbol, datanode,
    integer, tuple or ArrayType.Extent type.

    '''
    scalar_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [None])
    assert ("ArrayType shape-list elements can only be 'int', "
            "ArrayType.Extent, 'DataNode' or a 2-tuple thereof but found "
            "'NoneType'." in str(excinfo.value))


@pytest.mark.xfail(reason="issue #1089. Support for this check needs to be"
                   "implemented")
def test_arraytype_invalid_shape_dimension_3():
    '''Test that the ArrayType class raises an exception when one of the
    dimensions of the shape list argument is a DataNode that contains
    a local datasymbol that does not have a constant value (as this
    will not be initialised).

    '''
    scalar_type = ScalarType(ScalarType.Intrinsic.INTEGER, 4)
    data_symbol = DataSymbol("var", scalar_type)
    one = Literal("1", scalar_type)
    var_plus_1 = BinaryOperation.create(
        BinaryOperation.Operator.ADD, Reference(data_symbol), one)
    with pytest.raises(TypeError) as info:
        _ = ArrayType(scalar_type, [var_plus_1])
    assert ("If a local datasymbol is used as part of a dimension "
            "declaration then it should be a constant, but 'var' is "
            "not." in str(info.value))


def test_arraytype_invalid_shape_bounds():
    ''' Check that the ArrayType class raises the expected exception when
    one of the dimensions of the shape list is a tuple that does not contain
    either an int or a DataNode or is not a scalar. Also test when an invalid
    lower bound is specified.'''
    scalar_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [(1, 4, 1)])
    assert ("An ArrayType shape-list element specifying lower and upper bounds"
            " must be a 2-tuple but '(1, 4, 1)' has 3 entries" in
            str(excinfo.value))
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [(1, None)])
    assert ("ArrayType shape-list elements can only be 'int', ArrayType."
            "Extent, 'DataNode' or a 2-tuple thereof but found 'NoneType'." in
            str(excinfo.value))
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [(None, 1)])
    assert ("ArrayType shape-list elements can only be 'int', ArrayType."
            "Extent, 'DataNode' or a 2-tuple thereof but found 'NoneType'" in
            str(excinfo.value))
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [10, (None, 1)])
    assert ("ArrayType shape-list elements can only be 'int', ArrayType."
            "Extent, 'DataNode' or a 2-tuple thereof but found 'NoneType'" in
            str(excinfo.value))
    with pytest.raises(TypeError) as err:
        _ = ArrayType(scalar_type, [(ArrayType.Extent.ATTRIBUTE, 15)])
    assert ("If present, the lower bound in an ArrayType 'shape' must "
            "represent a value but found ArrayType.Extent" in str(err.value))
    scalar_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    symbol = DataSymbol("fred", scalar_type, initial_value=3.0)
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [(1, Reference(symbol))])
    assert (
        "If a DataSymbol is referenced in a dimension declaration then it "
        "should be an integer or of UnsupportedType or UnresolvedType, but "
        "'fred' is a 'Scalar<REAL, 4>'." in str(excinfo.value))
    array_type = ArrayType(ScalarType.integer_type(), [10])
    symbol = DataSymbol("jim", array_type)
    with pytest.raises(TypeError) as excinfo:
        _ = ArrayType(scalar_type, [(1, Reference(symbol))])
    assert ("If a DataSymbol is referenced in a dimension declaration then it "
            "should be a scalar but 'Reference[name:'jim']' is not." in
            str(excinfo.value))
    # If one dimension is DEFERRED then all must be.
    with pytest.raises(TypeError) as err:
        _ = ArrayType(scalar_type, [ArrayType.Extent.DEFERRED, 5])
    assert ("A declaration of an allocatable array must have the extent of "
            "every dimension as 'DEFERRED' but found shape: [<Extent.DEFERRED:"
            " 1>, 5]" in str(err.value))
    # An assumed-shape array must have ATTRIBUTE in every dimension.
    with pytest.raises(TypeError) as err:
        _ = ArrayType(scalar_type, [ArrayType.Extent.ATTRIBUTE, 5])
    assert ("An assumed-shape array must have every dimension unspecified "
            "(either as 'ATTRIBUTE' or with the upper bound as 'ATTRIBUTE') "
            "but found shape: [<Extent.ATTRIBUTE: 2>, 5]" in str(err.value))


def test_arraytype_shape_dim_from_parent_scope():
    ''' Check that the shape checking in the ArrayType class permits the
    use of a reference to a symbol in a parent scope. '''
    cont = Container("test_mod")
    dim_sym = cont.symbol_table.new_symbol("dim1", symbol_type=DataSymbol,
                                           datatype=ScalarType.integer_type())
    kernel1 = KernelSchedule.create("mod_1", SymbolTable(), [])
    cont.addchild(kernel1)
    asym = kernel1.symbol_table.new_symbol(
        "array1", symbol_type=DataSymbol,
        datatype=ArrayType(ScalarType.integer_type(), [Reference(dim_sym)]))
    assert isinstance(asym, DataSymbol)


def test_arraytype_str():
    '''Test that the ArrayType class str method works as expected.'''
    scalar_type = ScalarType(ScalarType.Intrinsic.INTEGER,
                             ScalarType.Precision.UNDEFINED)
    data_symbol = DataSymbol("var", scalar_type, is_constant=True,
                             initial_value=20)
    data_type = ArrayType(scalar_type, [10, Reference(data_symbol),
                                        (2, Reference(data_symbol)),
                                        (Reference(data_symbol), 10)])
    assert (str(data_type) == "Array<Scalar<INTEGER, UNDEFINED>,"
            " shape=[10, Reference[name:'var'], 2:Reference[name:'var'], "
            "Reference[name:'var']:10]>")
    data_type = ArrayType(scalar_type, [ArrayType.Extent.DEFERRED])
    assert (str(data_type) == "Array<Scalar<INTEGER, UNDEFINED>, "
            "shape=['DEFERRED']>")


def test_arraytype_str_invalid():
    '''Test that the ArrayType class str method raises an exception if an
    unsupported dimension type is found.

    '''
    scalar_type = ScalarType(ScalarType.Intrinsic.INTEGER, 4)
    array_type = ArrayType(scalar_type, [10])
    # Make one of the array dimensions an unsupported type
    array_type._shape = [Literal("10", ScalarType.integer_type())]
    with pytest.raises(InternalError) as excinfo:
        _ = str(array_type)
    assert ("Once constructed, every member of an ArrayType shape-list should "
            "either be an ArrayBounds object or an instance of ArrayType."
            "Extent but found 'Literal'" in str(excinfo.value))


def test_arraytype_immutable():
    '''Test that the scalartype attributes can't be modified'''
    scalar_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    data_type = ArrayType(scalar_type, [10, 10])
    with pytest.raises(AttributeError):
        data_type.intrinsic = ScalarType.Intrinsic.INTEGER
    with pytest.raises(AttributeError):
        data_type.precision = 8
    with pytest.raises(AttributeError):
        data_type.shape = []


def test_arraytype_eq():
    '''Test the equality operator for ArrayType.'''
    scalar_type = ScalarType(ScalarType.Intrinsic.REAL, 4)
    data_type1 = ArrayType(scalar_type, [10, 10])
    assert data_type1 == ArrayType(scalar_type, [10, 10])
    assert data_type1 != scalar_type
    assert data_type1 == ArrayType(
        scalar_type, [10, Literal("10", ScalarType.integer_type())])
    # Same type but different shape.
    assert data_type1 != ArrayType(scalar_type, [10])
    assert data_type1 != ArrayType(scalar_type, [10, 10, 5])
    assert data_type1 != ArrayType(scalar_type, [10, 5])
    assert data_type1 != ArrayType(scalar_type, [10, 5])
    sym = DataSymbol("nx", ScalarType.integer_type())
    assert data_type1 != ArrayType(scalar_type, [10, Reference(sym)])
    # Same shape but different type.
    dscalar_type = ScalarType(ScalarType.Intrinsic.REAL, 8)
    assert data_type1 != ArrayType(dscalar_type, [10, 10])
    iscalar_type = ScalarType(ScalarType.Intrinsic.INTEGER, 4)
    assert data_type1 != ArrayType(iscalar_type, [10, 10])


def test_arraytype_copy():
    '''Test the copy() method of ArrayType.'''
    sym1 = DataSymbol("alimit", ScalarType.integer_type())
    atype = ArrayType(ScalarType.integer_type(),
                      [Reference(sym1),
                       (Reference(sym1), Reference(sym1))])
    acopy = atype.copy()
    assert acopy == atype
    assert acopy is not atype
    # The Reference defining the upper bound should have been copied.
    assert acopy.shape[0].upper is not atype.shape[0].upper
    assert acopy.shape[1].lower is not atype.shape[1].lower
    # But the new Reference should still refer to the same Symbol.
    assert acopy.shape[0].upper.symbol is atype.shape[0].upper.symbol
    assert acopy.shape[1].lower.symbol is atype.shape[1].lower.symbol
    # When shape doesn't have set bounds.
    btype = ArrayType(ScalarType.integer_type(), [ArrayType.Extent.ATTRIBUTE])
    bcopy = btype.copy()
    assert bcopy == btype
    assert bcopy is not btype

    # Test when the precision of the scalar part of an ArrayType is a DataNode
    precis = Reference(sym1)
    btype = ArrayType(
        ScalarType(
            ScalarType.Intrinsic.INTEGER, precis,
        ),
        [ArrayType.Extent.DEFERRED]
    )
    bcopy = btype.copy()
    assert bcopy.intrinsic == ScalarType.Intrinsic.INTEGER
    # The precision should be equivalent to precis, but not the same object.
    assert bcopy.precision == precis
    assert bcopy.precision is not precis


@pytest.mark.parametrize("table", [None, SymbolTable()])
def test_arraytype_replace_symbols_using(table):
    '''Test that the replace_symbols_using method updates any symbol referred
    to by an ArrayType. We test when the new symbol(s) are supplied in a
    SymbolTable or identity mapping.

    '''
    sym1 = DataSymbol("alimit", ScalarType.integer_type())
    atype = ArrayType(ScalarType.integer_type(),
                      [Reference(sym1),
                       (Reference(sym1), Reference(sym1))])
    if table is not None:
        atype.replace_symbols_using(table)
        assert atype.shape[0].upper.symbol is sym1
        assert atype.shape[1].lower.symbol is sym1
        assert atype.shape[1].upper.symbol is sym1

    sym1_new = DataSymbol("alimit", ScalarType.integer_type())
    if table is not None:
        table.add(sym1_new)
        atype.replace_symbols_using(table)
    else:
        atype.replace_symbols_using({sym1: sym1_new})
    assert atype.shape[0].upper.symbol is sym1_new
    assert atype.shape[1].lower.symbol is sym1_new
    assert atype.shape[1].upper.symbol is sym1_new

    # Test when the intrinsic type of the array is given by a DataTypeSymbol.
    typesym = DataTypeSymbol("grid", UnresolvedType())
    btype = ArrayType(typesym, [Reference(sym1)])
    if table is not None:
        btype.replace_symbols_using(table)
    else:
        btype.replace_symbols_using({sym1: sym1_new})
    assert btype.shape[0].upper.symbol is sym1_new
    newtypesim = DataTypeSymbol("grid", UnresolvedType())
    if table is not None:
        table.add(newtypesim)
        btype.replace_symbols_using(table)
    else:
        btype.replace_symbols_using({typesym: newtypesim})
    assert btype.intrinsic is newtypesim

    # Test when the precision of the intrinsic type of the array is given
    # by a symbol.
    rdef = DataSymbol("rdef", ScalarType.integer_type())
    ctype = ArrayType(ScalarType(ScalarType.Intrinsic.REAL, Reference(rdef)),
                      [Reference(sym1)])
    if table is not None:
        ctype.replace_symbols_using(table)
    else:
        ctype.replace_symbols_using({sym1: sym1_new})
    assert ctype.precision.symbol is rdef
    assert ctype.shape[0].upper.symbol is sym1_new
    newrdef = DataSymbol("rdef", ScalarType.integer_type())
    if table is not None:
        table.add(newrdef)
        ctype.replace_symbols_using(table)
    else:
        ctype.replace_symbols_using({rdef: newrdef})
    assert ctype.precision.symbol is newrdef

    # Check that having an array dimension of unknown size is OK.
    dtype = ArrayType(ScalarType.integer_type(), [ArrayType.Extent.DEFERRED])
    if table is not None:
        dtype.replace_symbols_using(table)
        assert dtype == ArrayType(ScalarType.integer_type(),
                                  [ArrayType.Extent.DEFERRED])

    idef = DataSymbol("idef", ScalarType.integer_type())
    etype = ArrayType(ScalarType(ScalarType.Intrinsic.REAL, Reference(rdef)),
                      [Literal("10", ScalarType(ScalarType.Intrinsic.INTEGER,
                                                Reference(idef)))])
    if table is not None:
        etype.replace_symbols_using(table)
    assert etype.shape[0].upper.datatype.precision.symbol is idef
    newidef = DataSymbol("idef", ScalarType.integer_type())
    if table is not None:
        table.add(newidef)
        etype.replace_symbols_using(table)
    else:
        etype.replace_symbols_using({idef: newidef})
    assert etype.shape[0].upper.datatype.precision.symbol is newidef


def test_arraytype_get_all_accessed_symbols():
    '''Tests for the ArrayType.get_all_accessed_symbols() method.'''

    rdef = DataSymbol("rdef", ScalarType.integer_type())
    idef = DataSymbol("idef", ScalarType.integer_type())
    ndim = DataSymbol("ndim", ScalarType.integer_type())
    etype = ArrayType(ScalarType(ScalarType.Intrinsic.REAL, Reference(rdef)),
                      [Literal("10", ScalarType(ScalarType.Intrinsic.INTEGER,
                               Reference(idef))),
                       Reference(ndim)])
    dependent_symbols = etype.get_all_accessed_symbols()
    assert rdef in dependent_symbols
    assert idef in dependent_symbols
    assert ndim in dependent_symbols


# UnsupportedFortranType tests

def test_unsupported_fortran_type():
    ''' Check the constructor and 'declaration' property of the
    UnsupportedFortranType class. '''
    with pytest.raises(TypeError) as err:
        UnsupportedFortranType(1)
    assert ("constructor expects the original variable declaration as a "
            "string but got an argument of type 'int'" in str(err.value))
    decl = "type(some_type) :: var"
    utype = UnsupportedFortranType(decl)
    assert utype._type_text == ""
    assert utype._partial_datatype is None
    assert str(utype) == f"UnsupportedFortranType('{decl}')"
    assert utype._declaration == decl


def test_unsupported_fortran_type_optional_arg():
    '''Check the optional 'partial_datatype' argument of the
    UnsupportedFortranType class works as expected. Also check the getter
    method and the string methods work as expected when
    partial_datatype information is supplied.

    '''
    decl = "type(some_type) :: var"
    with pytest.raises(TypeError) as err:
        _ = UnsupportedFortranType(decl, partial_datatype="invalid")
    assert ("partial_datatype argument in UnsupportedFortranType "
            "initialisation should be a DataType, DataTypeSymbol, or "
            "NoneType, but found 'str'." in str(err.value))
    utype = UnsupportedFortranType(decl, partial_datatype=None)
    assert utype._partial_datatype is None
    assert utype.partial_datatype is None

    utype = UnsupportedFortranType(
        decl, partial_datatype=DataTypeSymbol("some_type", UnresolvedType()))
    assert isinstance(utype._partial_datatype, DataTypeSymbol)
    assert isinstance(utype.partial_datatype, DataTypeSymbol)
    assert utype.partial_datatype.name == "some_type"
    assert str(utype) == f"UnsupportedFortranType('{decl}')"


def test_unsupported_fortran_type_text():
    '''
    Check that the 'type_text' property returns the expected string and
    that the result is cached.
    '''
    decl = "type(some_type) :: var"
    utype = UnsupportedFortranType(decl)
    text = utype.type_text
    assert text == "TYPE(some_type)"
    # Calling it a second time should just return the previously cached
    # result.
    assert utype.type_text is text
    # Test for a SAVE for a common block.
    decl2 = "save :: /a_common_fault/"
    utype2 = UnsupportedFortranType(decl2)
    assert utype2.type_text == "SAVE"
    # Test for a Common block.
    decl3 = "common /name1/ a, b, c"
    utype3 = UnsupportedFortranType(decl3)
    assert utype3.type_text == "COMMON"


def test_unsupported_fortran_type_text_error():
    '''
    Check that the expected error is raised if the 'type_text' is requested
    for something that is not a straightforward declaration.
    '''
    decl = "10 format('4I4')"
    utype = UnsupportedFortranType(decl)
    with pytest.raises(NotImplementedError) as err:
        utype.type_text
    assert ("Cannot extract the declaration part from UnsupportedFortranType "
            "'10 format('4I4')'. Only Declaration_Construct, "
            "Type_Declaration_Stmt, Save_Stmt and Common_Stmt are supported "
            "but got 'Implicit_Part' from the parser." in str(err.value))
    # Valid Fortran but not a declaration.
    utype = UnsupportedFortranType("call fn(a)")
    with pytest.raises(NotImplementedError) as err:
        utype.type_text
    assert ("Cannot extract the declaration part from UnsupportedFortranType "
            "'call fn(a)' because parsing (attempting to match a "
            "Fortran2003.Specification_Part) failed." in str(err.value))
    # Invalid Fortran.
    utype = UnsupportedFortranType("not valid fortran")
    with pytest.raises(NotImplementedError) as err:
        utype.type_text
    assert ("Cannot extract the declaration part from UnsupportedFortranType "
            "'not valid fortran' because parsing (attempting to match a "
            "Fortran2003.Specification_Part) failed." in str(err.value))


def test_unsupported_fortran_type_eq():
    '''Test the equality operator for UnsupportedFortranType.'''
    decl = "type(some_type) :: var"
    utype = UnsupportedFortranType(decl)
    assert utype == UnsupportedFortranType(decl)
    assert utype != NoType()
    # Type is the same even if the variable name is different.
    assert utype == UnsupportedFortranType("type(some_type) :: var1")
    assert utype != UnsupportedFortranType("type(other_type) :: var")
    # A common block is the same type as another common block.
    assert (UnsupportedFortranType("common /how_common/ a, b, cc") ==
            UnsupportedFortranType("common /common_land/ a, b, cc"))
    # A SAVE statement is the same type as another SAVE statement.
    assert (UnsupportedFortranType("save :: /how_common/") ==
            UnsupportedFortranType("save :: blue_blood"))
    # Just sanity check that the type of a SAVE != that of a common.
    assert (UnsupportedFortranType("common /how_common/ a, b, cc") !=
            UnsupportedFortranType("save :: blue_blood"))


def test_unsupported_fortran_type_is_allocatable(fortran_reader):
    '''Test the is_allocatable() method of UnsupportedFortranType.'''
    code = '''
    subroutine test
      use some_mod, only: some_type, start, stop
      integer, parameter :: nelem = 4
      type(some_type), pointer :: var(nelem), var2(start:stop)
      type(some_type), target, allocatable :: var_alloc(:)
    end subroutine
    '''
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    vsym = routine.symbol_table.lookup("var")
    # Make sure we do indeed test the UnsupportedFortranType
    assert isinstance(vsym.datatype, UnsupportedFortranType)
    assert vsym.datatype.is_allocatable is False

    # Now test an allocatable array in an UnsupportedFortranType:
    vsym_alloc = routine.symbol_table.lookup("var_alloc")
    # Make sure we do indeed test the UnsupportedFortranType
    assert isinstance(vsym_alloc.datatype, UnsupportedFortranType)
    assert vsym_alloc.datatype.is_allocatable

    # Check the behaviour if partial_datatype is None
    unsup_type = UnsupportedFortranType("some_declaration",
                                        partial_datatype=None)
    assert unsup_type.is_allocatable is None


def test_unsupported_fortran_type_copy(fortran_reader):
    '''Test the copy() method of UnsupportedFortranType.'''
    code = '''
    subroutine test
      use some_mod, only: some_type, start, stop
      integer, parameter :: nelem = 4
      type(some_type), pointer :: var(nelem), var2(start:stop)
    end subroutine
    '''
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    vsym = routine.symbol_table.lookup("var")
    vtype = vsym.datatype
    assert isinstance(vtype, UnsupportedFortranType)
    cpytype = vtype.copy()
    assert isinstance(cpytype, UnsupportedFortranType)
    assert isinstance(cpytype.partial_datatype, ArrayType)
    # Reference to 'nelem' should be a copy.
    assert (cpytype.partial_datatype.shape[0] is not
            vtype.partial_datatype.shape[0])
    assert (cpytype.partial_datatype.shape[0].lower is not
            vtype.partial_datatype.shape[0].lower)
    assert (cpytype.partial_datatype.shape[0].upper is not
            vtype.partial_datatype.shape[0].upper)
    # But the symbol referred to should be the same.
    assert (cpytype.partial_datatype.shape[0].upper.symbol is
            vtype.partial_datatype.shape[0].upper.symbol)
    # The intrinsic type of the partial type should also be the same Symbol
    # in both cases.
    stype = routine.symbol_table.lookup("some_type")
    assert vtype.intrinsic is stype
    assert cpytype.intrinsic is stype
    # Repeat check when array lower bound is also a Reference.
    var2 = routine.symbol_table.lookup("var2")
    v2type = var2.datatype
    v2copy = v2type.copy()
    assert (v2type.partial_datatype.shape[0].lower is not
            v2copy.partial_datatype.shape[0].lower)
    assert (v2type.partial_datatype.shape[0].lower.symbol is
            v2copy.partial_datatype.shape[0].lower.symbol)


def test_unsupported_fortran_type_replace_symbols():
    '''Test that replace_symbols_using() correctly updates Symbols in
    the _partial_datatype.

    '''
    decl = "type(some_type), dimension(nelem) :: var"
    stype = DataTypeSymbol("some_type", UnresolvedType())
    nelem = DataSymbol("nelem", ScalarType.integer_type())
    ptype = ArrayType(stype, [Reference(nelem)])
    utype = UnsupportedFortranType(decl, partial_datatype=ptype)
    table = SymbolTable()
    utype.replace_symbols_using(table)
    assert utype.partial_datatype.shape[0].upper.symbol is nelem
    newnelem = nelem.copy()
    table.add(newnelem)
    utype.replace_symbols_using(table)
    assert utype.partial_datatype.shape[0].upper.symbol is newnelem
    wp = DataSymbol("wp", ScalarType.integer_type())
    ptype2 = ScalarType(ScalarType.Intrinsic.REAL, Reference(wp))
    decl2 = "real(kind=wp), pointer :: var"
    stype2 = UnsupportedFortranType(decl2, partial_datatype=ptype2)
    stype2.replace_symbols_using(table)
    assert stype2.partial_datatype.precision.symbol is wp
    newp = wp.copy()
    table.add(newp)
    stype2.replace_symbols_using(table)
    assert stype2.partial_datatype.precision.symbol is newp


def test_unsupported_fortran_type_get_all_accessed_symbols():
    '''
    Test the get_all_accessed_symbols() method of UnsupportedFortranType.
    '''
    decl = "type(some_type), dimension(nelem) :: var"
    stype = DataTypeSymbol("some_type", UnresolvedType())
    nelem = DataSymbol("nelem", ScalarType.integer_type())
    ptype = ArrayType(stype, [Reference(nelem)])
    utype = UnsupportedFortranType(decl, partial_datatype=ptype)
    dependent_symbols = utype.get_all_accessed_symbols()
    assert nelem in dependent_symbols
    assert stype in dependent_symbols

    decl2 = "type(some_type), pointer :: var"
    u2type = UnsupportedFortranType(decl2, partial_datatype=stype)
    dependent_symbols = u2type.get_all_accessed_symbols()
    assert stype in dependent_symbols


# StructureType tests

def test_structure_type():
    ''' Check the StructureType constructor and that we can add components. '''
    stype = StructureType()
    assert str(stype) == "StructureType<>"
    assert not stype.components
    stype.add(StructureType.ComponentType(
        "flaG", ScalarType.integer_type(), Symbol.Visibility.PUBLIC, None))
    # Lookup is not case sensitive
    flag = stype.lookup("flag")
    # But we retain information on the original capitalisation
    assert flag.name == "flaG"
    assert not flag.initial_value
    assert isinstance(flag, StructureType.ComponentType)
    stype.add(StructureType.ComponentType(
        "flag2", ScalarType.integer_type(), Symbol.Visibility.PUBLIC,
        Literal("1", ScalarType.integer_type())))
    flag2 = stype.lookup("flag2")
    assert isinstance(flag2, StructureType.ComponentType)
    assert flag2.initial_value.value == "1"
    with pytest.raises(TypeError) as err:
        StructureType.ComponentType(1, ScalarType.integer_type(),
                                    Symbol.Visibility.PUBLIC, None)
    assert ("name of a component of a StructureType must be a 'str' but got "
            "'int'" in str(err.value))
    with pytest.raises(TypeError) as err:
        StructureType.ComponentType("hello", "hello",
                                    Symbol.Visibility.PUBLIC, None)
    assert ("type of a component of a StructureType must be a 'DataType' "
            "or 'DataTypeSymbol' but got 'str'" in str(err.value))
    with pytest.raises(TypeError) as err:
        StructureType.ComponentType("hello", ScalarType.integer_type(),
                                    "hello", None)
    assert ("visibility of a component of a StructureType must be an instance "
            "of 'Symbol.Visibility' but got 'str'" in str(err.value))
    with pytest.raises(TypeError) as err:
        StructureType.ComponentType(
            "hello", ScalarType.integer_type(), Symbol.Visibility.PUBLIC,
            "Hello")
    assert ("The initial value of a component of a StructureType must be "
            "None or an instance of 'DataNode', but got 'str'."
            in str(err.value))
    with pytest.raises(TypeError) as err:
        StructureType.ComponentType(
            "hello", ScalarType.integer_type(), Symbol.Visibility.PUBLIC,
            None, _preceding_comment=None)
    assert ("The preceding_comment of a component of a StructureType "
            "must be a 'str' but got 'NoneType'" in str(err.value))
    with pytest.raises(TypeError) as err:
        StructureType.ComponentType(
            "hello", ScalarType.integer_type(), Symbol.Visibility.PUBLIC,
            None, _inline_comment=None)
    assert ("The inline_comment of a component of a StructureType "
            "must be a 'str' but got 'NoneType'" in str(err.value))

    with pytest.raises(KeyError):
        stype.lookup("missing")
    # Cannot have a recursive type definition
    with pytest.raises(TypeError) as err:
        stype.add(StructureType.ComponentType(
            "hello", stype, Symbol.Visibility.PUBLIC, None))
    assert ("attempting to add component 'hello' - a StructureType definition "
            "cannot be recursive" in str(err.value))
    with pytest.raises(TypeError) as err:
        stype.add("invalid")
    assert ("component added to a StructureType must be an instance of "
            "'StructureType.ComponentType' but got 'str'" in str(err.value))
    assert stype.is_allocatable is False


def test_create_structuretype():
    ''' Test the create() method of StructureType. '''
    # One member will have its type defined by a DataTypeSymbol
    # One member will have its initial value defined by the
    # default.
    tsymbol = DataTypeSymbol("my_type", UnresolvedType())
    stype = StructureType.create(
        [
            StructureType.ComponentType(
                "fred",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "george",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
            StructureType.ComponentType(
                "barry", tsymbol, Symbol.Visibility.PUBLIC
            ),
        ]
    )
    assert len(stype.components) == 3
    george = stype.lookup("george")
    assert isinstance(george, StructureType.ComponentType)
    assert george.name == "george"
    assert george.datatype == ScalarType.real_type()
    assert george.visibility == Symbol.Visibility.PRIVATE
    assert george.initial_value.value == "1.0"
    barry = stype.lookup("barry")
    assert isinstance(barry, StructureType.ComponentType)
    assert barry.datatype is tsymbol
    assert barry.visibility == Symbol.Visibility.PUBLIC
    assert not barry.initial_value
    with pytest.raises(TypeError) as err:
        StructureType.create(
            [("fred", ScalarType.integer_type(), Symbol.Visibility.PUBLIC)]
        )
    assert ("component added to a StructureType must be an instance of "
            "'StructureType.ComponentType' but got 'tuple'" in str(err.value))


def test_create_structuretype_procedures_and_extends():
    '''Test creation of a StructureType with procedure components and an
    extended type.'''
    target = Symbol("target")
    parent_type = Symbol("parent_type")
    stype = StructureType.create(
        [],
        [
            StructureType.ComponentType(
                "ProC",
                UnresolvedType(),
                Symbol.Visibility.PRIVATE,
                Reference(target),
                "Before",
                "After",
            )
        ],
        extends=parent_type,
    )

    assert stype.extends is parent_type
    assert list(stype.procedure_components) == ["proc"]
    # Both lookup methods are case insensitive and the general lookup method
    # also searches procedure components.
    proc = stype.lookup("PROC")
    assert proc is stype.lookup("pRoC")
    assert proc.name == "ProC"
    assert isinstance(proc.datatype, UnresolvedType)
    assert proc.visibility == Symbol.Visibility.PRIVATE
    assert proc.initial_value.symbol is target
    assert proc.preceding_comment == "Before"
    assert proc.inline_comment == "After"

    with pytest.raises(TypeError) as err:
        StructureType.create(
            [], [("proc", UnresolvedType(), Symbol.Visibility.PUBLIC)]
        )
    assert ("procedure component added to a StructureType must be an instance "
            "of 'StructureType.ComponentType' but got 'tuple'" in
            str(err.value))

    with pytest.raises(TypeError) as err:
        stype.extends = "invalid"
    assert ("The type that a StructureType extends must be a Symbol but got "
            "'str'." in str(err.value))


@pytest.mark.parametrize(
    "arguments, expected",
    [
        ((1, UnresolvedType(), Symbol.Visibility.PUBLIC),
         "name of a component of a StructureType must be a 'str' "
         "but got 'int'"),
        (("proc", "invalid", Symbol.Visibility.PUBLIC),
         "type of a component of a StructureType must be a 'DataType' or "
         "'DataTypeSymbol' but got 'str'"),
        (("proc", UnresolvedType(), "invalid"),
         "visibility of a component of a StructureType must be an "
         "instance of 'Symbol.Visibility' but got 'str'"),
        (("proc", UnresolvedType(), Symbol.Visibility.PUBLIC, "invalid"),
         "initial value of a component of a StructureType must be None or an "
         "instance of 'DataNode', but got 'str'"),
        (("proc", UnresolvedType(), Symbol.Visibility.PUBLIC, None, None),
         "preceding_comment of a component of a StructureType must "
         "be a 'str' but got 'NoneType'"),
        (("proc", UnresolvedType(), Symbol.Visibility.PUBLIC, None, "", None),
         "inline_comment of a component of a StructureType must be "
         "a 'str' but got 'NoneType'")
    ])
def test_structuretype_component_errors(arguments, expected):
    '''Test common validation when constructing a component.'''
    with pytest.raises(TypeError) as err:
        StructureType.ComponentType(*arguments)
    assert expected in str(err.value)


def test_structuretype_add_procedure_errors():
    '''Test procedure-specific validation when adding a component.'''
    stype = StructureType()
    with pytest.raises(TypeError) as err:
        stype.add_procedure_component("invalid")
    assert ("procedure component added to a StructureType must be an instance "
            "of 'StructureType.ComponentType' but got 'str'" in str(err.value))

    component = StructureType.ComponentType(
        "proc", DataTypeSymbol("proc_type", UnresolvedType()),
        Symbol.Visibility.PUBLIC, None)
    with pytest.raises(TypeError) as err:
        stype.add_procedure_component(component)
    assert ("type of a procedure component of a StructureType must be a "
            "'DataType' but got 'DataTypeSymbol'" in str(err.value))

    component = StructureType.ComponentType(
        "proc", UnresolvedType(), Symbol.Visibility.PUBLIC,
        Literal("1", ScalarType.integer_type()))
    with pytest.raises(TypeError) as err:
        stype.add_procedure_component(component)
    assert ("initial value of a procedure component of a StructureType must "
            "be None or a Reference to a Symbol but got 'Literal'" in
            str(err.value))


def test_structuretype_eq():
    '''Test the equality operator of StructureType.'''
    stype = StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "peggy",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
        ]
    )
    assert stype == StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "peggy",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
        ]
    )
    # Something that is not a StructureType
    assert stype != NoType()
    # Something that is not a ComponentType
    assert stype.components['nancy'] != "invalid"
    # Component with a different name.
    assert stype != StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "roger",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
        ]
    )
    # Component with a different type.
    assert stype != StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "peggy",
                ScalarType.integer_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
        ]
    )
    # Component with a different visibility.
    assert stype != StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "peggy",
                ScalarType.real_type(),
                Symbol.Visibility.PUBLIC,
                Literal("1.0", ScalarType.real_type()),
            ),
        ]
    )
    # Component with a different initialisation
    assert stype != StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "peggy",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                None,
            ),
        ]
    )
    # Different number of components.
    assert stype != StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "peggy",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
            StructureType.ComponentType(
                "roger",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
        ]
    )

    procedure = [StructureType.ComponentType(
        "proc", UnresolvedType(), Symbol.Visibility.PUBLIC)]
    proc_stype = StructureType.create([], procedure)
    assert proc_stype == StructureType.create([], procedure)
    assert proc_stype != StructureType()

    parent = Symbol("parent")
    extended = StructureType.create([], extends=parent)
    assert extended == StructureType.create([], extends=parent)
    assert extended != StructureType.create([], extends=Symbol("parent"))


@pytest.mark.parametrize("table", [None, SymbolTable()])
def test_structuretype_replace_symbols(table):
    '''Test that replace_symbols_using() correctly updates any Symbols referred
    to within a StructureType.

    '''
    tsymbol = DataTypeSymbol("my_type", UnresolvedType())
    stype = StructureType.create(
        [
            StructureType.ComponentType(
                "fred",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "george",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
            StructureType.ComponentType(
                "barry", tsymbol, Symbol.Visibility.PUBLIC, None
            ),
        ]
    )
    assert stype.components["barry"].datatype is tsymbol
    if table is not None:
        # Empty table should do nothing.
        stype.replace_symbols_using(table)
        assert stype.components["barry"].datatype is tsymbol
    newtsymbol = DataTypeSymbol("my_type", UnresolvedType())
    if table is not None:
        table.add(newtsymbol)
        stype.replace_symbols_using(table)
    else:
        stype.replace_symbols_using({tsymbol: newtsymbol})
        # An identity mapping for an unrelated symbol does nothing.
        unrelated = DataTypeSymbol("not_used", UnresolvedType())
        stype.replace_symbols_using({unrelated: unrelated.copy()})
    assert stype.components["barry"].datatype is newtsymbol


@pytest.mark.parametrize("use_table", [False, True])
def test_structuretype_replace_procedure_and_extends(use_table):
    '''Test symbol replacement in procedure components and EXTENDS.'''
    original = Symbol("dependency")
    proc_type = ArrayType(ScalarType.real_type(), [Reference(original)])
    stype = StructureType.create(
        [],
        [
            StructureType.ComponentType(
                "proc",
                proc_type,
                Symbol.Visibility.PUBLIC,
                Reference(original),
                "Before",
                "After",
            ),
            StructureType.ComponentType(
                "no_target", UnresolvedType(), Symbol.Visibility.PRIVATE
            ),
        ],
        extends=original,
    )

    # A non-matching identity mapping or an empty table must leave all
    # references to the original symbol unchanged.
    if use_table:
        empty_table = SymbolTable()
        stype.replace_symbols_using(empty_table)
    else:
        stype.replace_symbols_using({Symbol("unrelated"): original})
    proc = stype.procedure_components["proc"]
    assert proc.datatype.shape[0].upper.symbol is original
    assert proc.initial_value.symbol is original
    assert stype.procedure_components["no_target"].initial_value is None
    assert stype.extends is original

    # A new symbol with the same name should replace the original
    replacement = Symbol("dependency")
    if use_table:
        table = SymbolTable()
        table.add(replacement)
        stype.replace_symbols_using(table)
    else:
        stype.replace_symbols_using({original: replacement})

    proc = stype.procedure_components["proc"]
    assert proc.datatype.shape[0].upper.symbol is replacement
    assert proc.initial_value.symbol is replacement
    assert stype.procedure_components["no_target"].initial_value is None
    assert proc.preceding_comment == "Before"
    assert proc.inline_comment == "After"
    assert stype.extends is replacement


def test_structuretype_get_all_accessed_symbols():
    '''Tests for the get_all_accessed_symbols() method of StructureType.'''
    tsymbol = DataTypeSymbol("my_type", UnresolvedType())
    ndim = Symbol("ndim")
    atype = ArrayType(ScalarType.real_type(), [Reference(ndim)])
    proc_ndim = Symbol("proc_ndim")
    proc_target = Symbol("proc_target")
    parent_type = Symbol("parent_type")
    proc_type = ArrayType(ScalarType.real_type(), [Reference(proc_ndim)])
    stype = StructureType.create(
        [
            StructureType.ComponentType(
                "fred",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "george",
                atype,
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
            StructureType.ComponentType(
                "barry", tsymbol, Symbol.Visibility.PUBLIC, None
            ),
        ],
        [
            StructureType.ComponentType(
                "proc",
                proc_type,
                Symbol.Visibility.PUBLIC,
                Reference(proc_target),
            ),
            StructureType.ComponentType(
                "no_target", UnresolvedType(), Symbol.Visibility.PRIVATE
            ),
        ],
        extends=parent_type,
    )
    dependent_symbols = stype.get_all_accessed_symbols()
    assert tsymbol in dependent_symbols
    assert ndim in dependent_symbols
    assert proc_ndim in dependent_symbols
    assert proc_target in dependent_symbols
    assert parent_type in dependent_symbols


def test_structuretype_componenttype_eq():
    '''Test that the equality operator of StructureType.ComponentType does
    not take the preceding_comment and inline_comment into account.
    '''
    comp1 = StructureType.ComponentType("fred", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None)
    comp2 = StructureType.ComponentType("fred", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None)
    assert comp1 == comp2

    comp1 = StructureType.ComponentType("fred", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None,
                                        "A comment")
    comp2 = StructureType.ComponentType("fred", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None,
                                        "Another comment")
    assert comp1 == comp2

    comp1 = StructureType.ComponentType("fred", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None,
                                        _inline_comment="A comment")
    comp2 = StructureType.ComponentType("fred", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None,
                                        _inline_comment="Another comment")
    assert comp1 == comp2

    comp1 = StructureType.ComponentType("fred", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None)
    comp2 = StructureType.ComponentType("george", ScalarType.integer_type(),
                                        Symbol.Visibility.PUBLIC, None)
    assert comp1 != comp2


def test_structuretype___copy__():
    '''Test the __copy__ method of StructureType.'''
    target = Symbol("target")
    parent_type = Symbol("parent_type")
    stype = StructureType.create(
        [
            StructureType.ComponentType(
                "nancy",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            ),
            StructureType.ComponentType(
                "peggy",
                ScalarType.real_type(),
                Symbol.Visibility.PRIVATE,
                Literal("1.0", ScalarType.real_type()),
            ),
        ],
        [
            StructureType.ComponentType(
                "proc",
                UnresolvedType(),
                Symbol.Visibility.PUBLIC,
                Reference(target),
                "Before",
                "After",
            )
        ],
        extends=parent_type,
    )
    copied = stype.__copy__()
    assert copied == stype
    assert copied is not stype
    # The components should be the same objects
    assert copied.components["nancy"] is stype.components["nancy"]
    assert copied.components["peggy"] is stype.components["peggy"]
    assert copied.procedure_components["proc"] is \
        stype.procedure_components["proc"]
    assert copied.procedure_components["proc"].preceding_comment == "Before"
    assert copied.procedure_components["proc"].inline_comment == "After"
    assert copied.extends is parent_type


def test_copy_with_recursions(fortran_reader):
    '''Test the copy operation when the datatypes contain recursions between
    them.'''
    code = '''
    MODULE recursions
       IMPLICIT NONE

       TYPE(recursive_type), POINTER :: use_before_decl
       TYPE recursive_type
          TYPE(recursive_type) :: supported
          TYPE(recursive_type), POINTER :: unsupported
       END TYPE recursive_type
       TYPE(recursive_type), POINTER :: use_after_decl

    CONTAINS
       SUBROUTINE mysub(arg)
          TYPE(recursive_type), POINTER, INTENT(inout) :: arg
       END SUBROUTINE mysub

    END MODULE recursions
    '''
    psyir = fortran_reader.psyir_from_source(code)
    copiedtree = psyir.copy()

    original_type = psyir.children[0].symbol_table.lookup("recursive_type")
    copied_type = copiedtree.children[0].symbol_table.lookup("recursive_type")
    assert copied_type is not original_type

    # Both components of the copied type must refer to the copied type symbol,
    # and the equivalent components in the original must remain unchanged.
    original_supported = original_type.datatype.lookup("supported").datatype
    copied_supported = copied_type.datatype.lookup("supported").datatype
    assert original_supported is original_type
    assert copied_supported is copied_type

    original_unsupported = original_type.datatype.lookup(
        "unsupported").datatype.partial_datatype
    copied_unsupported = copied_type.datatype.lookup(
        "unsupported").datatype.partial_datatype
    assert original_unsupported is original_type
    assert copied_unsupported is copied_type

    # Symbols declared both before and after the type definition must refer to
    # the type symbol belonging to their respective trees.
    for name in ["use_before_decl", "use_after_decl"]:
        original_symbol = psyir.children[0].symbol_table.lookup(name)
        copied_symbol = copiedtree.children[0].symbol_table.lookup(name)
        assert copied_symbol is not original_symbol
        assert copied_symbol.datatype is not original_symbol.datatype
        assert original_symbol.datatype.partial_datatype is original_type
        assert copied_symbol.datatype.partial_datatype is copied_type

    # The routine arguments must similarly refer to the type symbol belonging
    # to their respective trees.
    original_arg = psyir.walk(Routine)[0].symbol_table.lookup("arg")
    copied_arg = copiedtree.walk(Routine)[0].symbol_table.lookup("arg")
    assert copied_arg is not original_arg
    assert original_arg.datatype.partial_datatype is original_type
    assert copied_arg.datatype.partial_datatype is copied_type


def test_intrinsic_external_property_scalartype():
    """Tests the behaviour intrinsic_external_property setters and getters."""
    type1 =  ScalarType(ScalarType.Intrinsic.INTEGER,
                        ScalarType.Precision.SINGLE)
    assert type1.intrinsic_external_property == DataType.IntrinsicExternalProperty.NONE

    with pytest.raises(TypeError,
                       match="intrinsic_external_property of ScalarType must be an "
                             "IntrinsicExternalProperty but found 'int'."):
        type1.intrinsic_external_property = 1

    type1.intrinsic_external_property = DataType.IntrinsicExternalProperty.INTRINSIC
    assert (type1.intrinsic_external_property ==
            DataType.IntrinsicExternalProperty.INTRINSIC)

    copy = type1.copy()
    assert (copy.intrinsic_external_property ==
            DataType.IntrinsicExternalProperty.INTRINSIC)
