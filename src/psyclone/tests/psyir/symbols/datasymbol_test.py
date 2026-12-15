# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Perform py.test tests on the psygen.psyir.symbols.datasymbols file '''

import pytest
from fparser.common.readfortran import FortranStringReader
from fparser.two import Fortran2003

from psyclone.psyir.nodes import (
    BinaryOperation,
    CodeBlock,
    Fparser2CodeBlock,
    IntrinsicCall,
    Literal,
    OMPDeclareTargetDirective,
    OMPDeclareTargetVariable,
    Reference,
    Return,
)
from psyclone.psyir.symbols import (
    ArgumentInterface,
    ArrayType,
    AutomaticInterface,
    ContainerSymbol,
    DataSymbol,
    DataTypeSymbol,
    ImportInterface,
    ScalarType,
    StaticInterface,
    Symbol,
    SymbolError,
    SymbolTable,
    UnresolvedInterface,
    UnresolvedType,
    UnsupportedFortranType,
)


def test_datasymbol_initialisation():
    '''Test that a DataSymbol instance can be created when valid arguments are
    given, otherwise raise relevant exceptions.'''

    # Test with valid arguments
    assert isinstance(DataSymbol('a', ScalarType.real_single_type()),
                      DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.real_double_type()),
                      DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.real4_type()), DataSymbol)
    kind = DataSymbol('r_def', ScalarType.integer_single_type())
    real_kind_type = ScalarType(ScalarType.Intrinsic.REAL, Reference(kind))
    assert isinstance(DataSymbol('a', real_kind_type),
                      DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.integer_single_type()),
                      DataSymbol)
    # Run-time constant with no interface specified.
    sym = DataSymbol('a', ScalarType.real_double_type(), is_constant=True,
                     initial_value=0.0)
    assert isinstance(sym, DataSymbol)
    assert sym.is_constant
    # Interface defaults to static for a constant with initial value.
    assert sym.is_static

    # Run-time constant can only have StaticInterface, UnresolvedInterface
    # or ImportInterface.
    with pytest.raises(ValueError) as err:
        _ = DataSymbol('a', ScalarType.integer_double_type(), is_constant=True,
                       interface=StaticInterface())
    assert ("DataSymbol 'a' cannot be a constant because it does not have an "
            "initial value or an import or unresolved interface."
            in str(err.value))

    assert isinstance(DataSymbol('a', ScalarType.integer4_type()),
                      DataSymbol)

    assert isinstance(DataSymbol('a', ScalarType.character_type()), DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.character_type(),
                                 is_constant=True,
                                 initial_value="hello"), DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.boolean_type()), DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.boolean_type(),
                                 is_constant=True,
                                 initial_value=False),
                      DataSymbol)
    array_type = ArrayType(ScalarType.real_single_type(),
                           [ArrayType.Extent.ATTRIBUTE])
    assert isinstance(DataSymbol('a', array_type), DataSymbol)

    array_type = ArrayType(ScalarType.real_single_type(), [3])
    assert isinstance(DataSymbol('a', array_type), DataSymbol)
    with pytest.raises(TypeError) as err:
        _ = ArrayType(ScalarType.real_single_type(),
                      [3, ArrayType.Extent.ATTRIBUTE])
    assert ("An assumed-shape array must have every dimension unspecified "
            "(either as 'ATTRIBUTE' or with the upper bound as 'ATTRIBUTE') "
            "but found shape: [3, <Extent.ATTRIBUTE: 2>]" in str(err.value))
    array_type = ArrayType(ScalarType.real_single_type(),
                           [ArrayType.Extent.ATTRIBUTE,
                            ArrayType.Extent.ATTRIBUTE])
    assert isinstance(DataSymbol('a', array_type), DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.real_single_type()),
                      DataSymbol)
    assert isinstance(DataSymbol('a', ScalarType.real8_type()), DataSymbol)
    dim = DataSymbol('dim', ScalarType.integer_single_type(),
                     interface=UnresolvedInterface())
    array_type = ArrayType(ScalarType.real_single_type(), [Reference(dim)])
    assert isinstance(DataSymbol('a', array_type), DataSymbol)
    array_type = ArrayType(ScalarType.real_single_type(),
                           [3, Reference(dim), 4])
    assert isinstance(DataSymbol('a', array_type), DataSymbol)
    assert isinstance(
        DataSymbol('a', ScalarType.real_single_type(),
                   interface=ArgumentInterface(
                       ArgumentInterface.Access.READWRITE)), DataSymbol)
    assert isinstance(
        DataSymbol('a', ScalarType.real_single_type(),
                   visibility=Symbol.Visibility.PRIVATE), DataSymbol)
    assert isinstance(DataSymbol('field', DataTypeSymbol("field_type",
                                                         UnresolvedType())),
                      DataSymbol)


def test_datasymbol_specialise_and_process_arguments():
    ''' Tests that a DataSymbol created from a specialisation instead of
    the constructor deals with the arguments as expected.'''

    # Try to make a DataSymbol without a datatype
    sym1 = Symbol("symbol1")
    with pytest.raises(AttributeError) as error:
        sym1.specialise(DataSymbol)
    assert "Missing mandatory 'datatype' attribute" in str(error.value)

    # Include a datatype
    sym2 = Symbol("symbol2")
    sym2.specialise(DataSymbol, datatype=ScalarType.real_single_type())
    assert sym2.datatype == ScalarType.real_single_type()
    assert sym2.is_constant is False
    assert sym2.initial_value is None

    # Include an initial_value
    sym3 = Symbol("symbol3")
    sym3.specialise(DataSymbol, datatype=ScalarType.real_single_type(),
                    initial_value=3.14)
    assert sym3.datatype == ScalarType.real_single_type()
    assert isinstance(sym3.initial_value, Literal)
    assert sym3.initial_value.value == '3.14'

    # Include an initial_value of the wrong type
    sym4 = Symbol("symbol4")
    with pytest.raises(ValueError) as error:
        sym4.specialise(DataSymbol, datatype=ScalarType.integer_single_type(),
                        initial_value=3.14)
    assert ("This DataSymbol instance datatype is 'Scalar<INTEGER, SINGLE>' "
            "meaning the initial value should be"
            in str(error.value))

    # Attempt to specify that the symbol is constant but without providing an
    # initial value.
    sym5 = Symbol("symbol5")
    with pytest.raises(ValueError) as error:
        sym5.specialise(DataSymbol, datatype=ScalarType.integer_single_type(),
                        is_constant=True)
    assert ("DataSymbol 'symbol5' cannot be a constant because it does not "
            "have an initial value or an import or unresolved interface."
            in str(error.value))
    # The absence of an initial value is permitted if the symbol has an
    # ImportInterface.
    csym = ContainerSymbol("some_mod")
    sym6 = Symbol("symbol6")
    sym6.specialise(DataSymbol, datatype=ScalarType.integer_single_type(),
                    is_constant=True, interface=ImportInterface(csym))
    assert sym6.is_constant
    assert sym6.is_import
    # It is also permitted if the symbol is of UnsupportedType.
    sym7 = Symbol("symbol7")
    sym7.specialise(DataSymbol,
                    datatype=UnsupportedFortranType("integer :: symbol7 = 5"),
                    is_constant=True)
    assert sym7.is_constant
    assert sym7.is_static
    sym8 = Symbol("symbol8")
    with pytest.raises(ValueError) as err:
        sym8.specialise(
            DataSymbol, datatype=ScalarType.integer_single_type(),
            is_constant=True,
            initial_value=Literal("1", ScalarType.integer_single_type()),
            interface=ArgumentInterface(ArgumentInterface.Access.READ))
    assert ("Error setting initial value for symbol 'symbol8'. A DataSymbol "
            "with an ArgumentInterface can not have an initial value."
            in str(err.value))


def test_datasymbol_can_be_printed():
    '''Test that a DataSymbol instance can always be printed. (i.e. is
    initialised fully.)'''
    symbol = DataSymbol("sname", ScalarType.real_single_type())
    assert "sname: DataSymbol<Scalar<REAL, SINGLE>, Automatic>" in str(symbol)

    sym1 = DataSymbol("s1", ScalarType.integer_single_type(),
                      interface=UnresolvedInterface())
    assert "s1: DataSymbol<Scalar<INTEGER, SINGLE>, Unresolved>" in str(sym1)

    array_type = ArrayType(ScalarType.real_single_type(),
                           [ArrayType.Extent.ATTRIBUTE,
                            ArrayType.Extent.ATTRIBUTE,
                            ArrayType.Extent.ATTRIBUTE])
    sym2 = DataSymbol("s2", array_type)
    assert ("s2: DataSymbol<Array<Scalar<REAL, SINGLE>, shape=['ATTRIBUTE', "
            "'ATTRIBUTE', 'ATTRIBUTE']>, Automatic>" in str(sym2))

    my_mod = ContainerSymbol("my_mod")
    sym3 = DataSymbol("s3", ScalarType.real_single_type(),
                      interface=ImportInterface(my_mod))
    assert ("s3: DataSymbol<Scalar<REAL, SINGLE>, Import(container='my_mod')>"
            in str(sym3))

    sym3 = DataSymbol("s3", ScalarType.integer_single_type(), initial_value=12)
    assert ("s3: DataSymbol<Scalar<INTEGER, SINGLE>, Automatic, "
            "initial_value=Literal"
            "[value:'12', Scalar<INTEGER, SINGLE>]>" in str(sym3))
    sym3.is_constant = True
    assert ("s3: DataSymbol<Scalar<INTEGER, SINGLE>, Automatic, "
            "initial_value=Literal"
            "[value:'12', Scalar<INTEGER, SINGLE>], constant=True>"
            in str(sym3))
    sym4 = DataSymbol("s4", ScalarType.integer_single_type(),
                      interface=UnresolvedInterface())
    assert "s4: DataSymbol<Scalar<INTEGER, SINGLE>, Unresolved>" in str(sym4)


def test_datasymbol_initial_value_setter():
    '''Test that a DataSymbol initial value can be set if given a new valid
    value.'''

    # Test with valid constant values
    sym = DataSymbol('a', ScalarType.integer_single_type(), initial_value=7)
    assert sym.initial_value.value == "7"
    sym.initial_value = 9
    assert sym.initial_value.value == "9"

    sym = DataSymbol('a', ScalarType.real_single_type(), initial_value=3.1415)
    assert sym.initial_value.value == "3.1415"
    sym.initial_value = 1.0
    assert sym.initial_value.value == "1.0"

    sym = DataSymbol('a', ScalarType.boolean_type(), initial_value=True)
    assert sym.initial_value.value == "true"
    sym.initial_value = False
    assert sym.initial_value.value == "false"

    # Test with valid constant expressions
    lhs = Literal('2', ScalarType.integer_single_type())
    rhs = Reference(DataSymbol('constval', ScalarType.integer_single_type()))
    ct_expr = BinaryOperation.create(BinaryOperation.Operator.ADD, lhs, rhs)
    sym = DataSymbol('a', ScalarType.integer_single_type(),
                     initial_value=ct_expr)
    assert isinstance(sym.initial_value, BinaryOperation)
    assert sym.initial_value is ct_expr

    # Test setting it back to nothing
    sym.initial_value = None
    assert sym.initial_value is None


def test_datasymbol_initial_value_setter_invalid():
    '''Test that the DataSymbol initial_value setter raises the appropriate
    error if an invalid value and/or datatype are given.'''

    # Test with invalid constant values
    sym = DataSymbol('a', UnresolvedType())
    with pytest.raises(ValueError) as error:
        sym.initial_value = 1.0
    assert ("Error setting initial value for symbol 'a'. A DataSymbol with an"
            " initial value must be a scalar, an array, a DataTypeSymbol,"
            " or an UnsupportedType but found 'UnresolvedType'."
            in str(error.value))

    # Test with invalid initial expressions
    ct_expr = Return()
    with pytest.raises(ValueError) as error:
        _ = DataSymbol('a', ScalarType.integer_single_type(),
                       initial_value=ct_expr)
    assert ("Error setting initial value for symbol 'a'. PSyIR static "
            "expressions can only contain PSyIR Literal, Operation, Reference,"
            " Call, CodeBlock, ArrayConstructor, or ComplexLiteral nodes"
            " but found:" in str(error.value))

    with pytest.raises(ValueError) as error:
        DataSymbol('a', ScalarType.integer_single_type(),
                   interface=ArgumentInterface(), initial_value=9)
    assert ("Error setting initial value for symbol 'a'. A DataSymbol with "
            "an ArgumentInterface can not have an initial value."
            in str(error.value))

    with pytest.raises(ValueError) as error:
        DataSymbol('a', ScalarType.integer_single_type(), initial_value=9.81)
    assert ("Error setting initial value for symbol 'a'. This DataSymbol "
            "instance datatype is 'Scalar<INTEGER, SINGLE>' meaning "
            "the initial value should be") in str(error.value)
    assert "'int'>' but found " in str(error.value)
    assert "'float'>'." in str(error.value)

    with pytest.raises(ValueError) as error:
        DataSymbol('a', ScalarType.character_type(), initial_value=42)
    assert ("Error setting initial value for symbol 'a'. This DataSymbol "
            "instance datatype is 'Scalar<CHARACTER, UNDEFINED, len:Literal["
            "value:'1', Scalar<INTEGER, UNDEFINED>]>' meaning "
            "the initial value should be") in str(error.value)
    assert "'str'>' but found " in str(error.value)
    assert "'int'>'." in str(error.value)

    with pytest.raises(ValueError) as error:
        DataSymbol('a', ScalarType.boolean_type(), initial_value="hello")
    assert ("Error setting initial value for symbol 'a'. This DataSymbol "
            "instance datatype is 'Scalar<BOOLEAN, UNDEFINED>' meaning "
            "the initial value should be") in str(error.value)
    assert "'bool'>' but found " in str(error.value)
    assert "'str'>'." in str(error.value)

    # is_constant specified but without an initial_value
    with pytest.raises(ValueError) as error:
        DataSymbol('a', ScalarType.boolean_type(), is_constant=True)
    assert ("DataSymbol 'a' cannot be a constant because it does not have an "
            "initial value or an import or unresolved interface."
            in str(error.value))


def test_datasymbol_is_constant():
    '''Test that the DataSymbol is_constant property returns True if a
    constant value is set and False if it is not.

    '''
    sym = DataSymbol('a', ScalarType.integer_single_type(), initial_value=9)
    assert not sym.is_constant
    sym.is_constant = True
    assert sym.is_constant
    with pytest.raises(ValueError) as err:
        sym.initial_value = None
    assert ("DataSymbol 'a' is a constant and not imported and therefore "
            "must have an initial value but got None" in str(err.value))
    sym.is_constant = False
    sym.initial_value = None
    with pytest.raises(ValueError) as err:
        sym.is_constant = True
    assert ("DataSymbol 'a' cannot be a constant because it does not have an "
            "initial value or an import or unresolved interface."
            in str(err.value))


@pytest.mark.usefixtures("parser")
def test_datasymbol_initial_value_codeblock():
    ''' Test that a DataSymbol can have a CodeBlock as its initial value. '''
    sym = DataSymbol('a', ScalarType.integer_single_type())
    reader = FortranStringReader(
        "INTEGER, PARAMETER :: a=SELECTED_REAL_KIND(6,37)")
    fparser2spec = Fortran2003.Specification_Part(reader).children[0]
    # We want the first child of the Initialization node in the parse tree as
    # the basis for our CodeBlock
    inits = Fortran2003.walk(fparser2spec, Fortran2003.Initialization)
    cblock = Fparser2CodeBlock(inits[0].children[1],
                               CodeBlock.Structure.EXPRESSION)
    assert sym.initial_value is None
    sym.initial_value = cblock
    assert isinstance(sym.initial_value, CodeBlock)


def test_datasymbol_scalar_array():
    '''Test that the DataSymbol property is_scalar returns True if the
    DataSymbol is a scalar and False if not and that the DataSymbol property
    is_array returns True if the DataSymbol is an array and False if not.

    '''
    sym1 = DataSymbol("s1", ScalarType.integer_single_type(),
                      interface=UnresolvedInterface())
    array_type = ArrayType(ScalarType.real_single_type(),
                           [3, 2, Reference(sym1)])
    sym2 = DataSymbol("s2", array_type)
    assert sym1.is_scalar
    assert not sym1.is_array
    assert not sym2.is_scalar
    assert sym2.is_array


def test_datasymbol_directives():
    '''Test the DataSymbol directives getter, setter and copy behavior.'''
    directive = OMPDeclareTargetVariable()
    symbol = DataSymbol("sym", ScalarType.integer_type(),
                        directives=directive)
    assert symbol.directives == [directive]
    assert directive.parent_symbol is symbol
    assert not hasattr(Symbol("generic"), "directives")

    specialised = Symbol("specialised")
    specialised.specialise(
        DataSymbol, datatype=ScalarType.integer_type(),
        directives=OMPDeclareTargetVariable())
    assert isinstance(specialised, DataSymbol)
    assert isinstance(specialised.directives[0], OMPDeclareTargetVariable)
    assert specialised.directives[0].parent_symbol is specialised

    symbol_copy = symbol.copy()
    # Copying the Symbol must create a copy of any associated Directives
    assert symbol_copy.directives[0] is not directive
    assert isinstance(symbol_copy.directives[0], OMPDeclareTargetVariable)
    assert symbol_copy.directives[0].parent_symbol is symbol_copy

    with pytest.raises(TypeError) as error:
        symbol.directives = OMPDeclareTargetDirective()
    assert ("The directive associated with a DataSymbol must subclass "
            "SymbolDirective, be a list of these or be None but got "
            "'OMPDeclareTargetDirective'." in str(error.value))

    new_symbol = DataSymbol("new", ScalarType.integer_type())
    with pytest.raises(SymbolError) as err:
        new_symbol.directives = directive
    assert "already associated with the symbol 'sym'" in str(err.value)

    # A list is copied.
    second = OMPDeclareTargetVariable()
    dlist = [directive, second]
    symbol.directives = dlist
    assert symbol.directives == dlist
    assert symbol.directives is not dlist
    assert second.parent_symbol is symbol

    symbol.directives = None
    assert symbol.directives == []


def test_datasymbol_copy_properties_directives():
    '''Check that copy_properties copies the directives and their owner.'''
    source = DataSymbol("source", ScalarType.integer_type(),
                        directives=OMPDeclareTargetVariable())
    target = DataSymbol("target", ScalarType.integer_type())

    target.copy_properties(source)

    assert target.directives[0] is not source.directives[0]
    assert isinstance(target.directives[0], OMPDeclareTargetVariable)
    assert target.directives[0].parent_symbol is target
    assert source.directives[0].parent_symbol is source

    source.directives = None
    target.copy_properties(source)
    assert target.directives == []


def test_datasymbol_table_duplicate_with_directives():
    '''Check a duplicated symbol's directives point to the duplicate.'''
    symbol_table = SymbolTable()
    original = DataSymbol(
        "field", ScalarType.integer_type(),
        directives=OMPDeclareTargetVariable())
    symbol_table.add(original)

    duplicate = original.copy()
    symbol_table.rename_symbol(original, "original_field")
    symbol_table.add(duplicate)

    assert original.directives[0].parent_symbol is original
    assert duplicate.directives[0].parent_symbol is duplicate
    assert (original.directives[0].parent_symbol is not
            duplicate.directives[0].parent_symbol)


def test_datasymbol_copy():
    '''Test that the DataSymbol copy method produces a faithful separate copy
    of the original symbol.

    '''
    nelem = DataSymbol("nelem", ScalarType.integer_single_type())
    array_type = ArrayType(ScalarType.real_single_type(),
                           [1, Reference(nelem)])
    symbol = DataSymbol("myname", array_type, initial_value=None,
                        interface=ArgumentInterface(
                            ArgumentInterface.Access.READWRITE))
    new_symbol = symbol.copy()

    # Check the new symbol has the same properties as the original
    assert symbol.name == new_symbol.name
    assert symbol.datatype == new_symbol.datatype
    assert symbol.shape[1].upper is not new_symbol.shape[1].upper
    assert symbol.shape[1].upper.symbol is new_symbol.shape[1].upper.symbol
    assert symbol.shape == new_symbol.shape
    assert symbol.initial_value == new_symbol.initial_value
    assert symbol.is_constant == new_symbol.is_constant
    assert symbol.interface == new_symbol.interface

    # Change the properties of the new symbol and check the original
    # is not affected. Can't check initial_value yet as we have a
    # shape value
    new_symbol._name = "new"
    new_symbol.datatype = ArrayType(ScalarType(ScalarType.Intrinsic.INTEGER,
                                               ScalarType.Precision.DOUBLE),
                                    [3, 4])
    new_symbol._interface = AutomaticInterface()

    assert symbol.name == "myname"
    assert symbol.datatype.intrinsic == ScalarType.Intrinsic.REAL
    assert symbol.datatype.precision == ScalarType.Precision.SINGLE
    assert len(symbol.shape) == 2
    assert isinstance(symbol.shape[0], ArrayType.ArrayBounds)
    assert isinstance(symbol.shape[0].lower, Literal)
    assert isinstance(symbol.shape[0].upper, Literal)
    assert symbol.shape[0].lower.value == "1"
    assert symbol.shape[0].upper.value == "1"
    assert (symbol.shape[0].upper.datatype.intrinsic ==
            ScalarType.Intrinsic.INTEGER)
    assert (symbol.shape[0].upper.datatype.precision ==
            ScalarType.Precision.UNDEFINED)
    assert isinstance(symbol.shape[1], ArrayType.ArrayBounds)
    assert isinstance(symbol.shape[1].lower, Literal)
    assert symbol.shape[1].lower.value == "1"
    assert isinstance(symbol.shape[1].upper, Reference)
    assert symbol.shape[1].upper.symbol is nelem
    assert (symbol.shape[1].upper.datatype.intrinsic ==
            ScalarType.Intrinsic.INTEGER)
    assert (symbol.shape[1].upper.datatype.precision ==
            ScalarType.Precision.SINGLE)
    assert symbol.initial_value is None

    # Now check initial_value
    new_symbol.initial_value = 3

    assert isinstance(symbol.shape[0].upper, Literal)
    assert symbol.shape[0].upper.value == "1"
    assert (symbol.shape[0].upper.datatype.intrinsic ==
            ScalarType.Intrinsic.INTEGER)
    assert (symbol.shape[0].upper.datatype.precision ==
            ScalarType.Precision.UNDEFINED)
    assert isinstance(symbol.shape[1].upper, Reference)
    assert symbol.shape[1].upper.symbol is nelem
    assert (symbol.shape[1].upper.datatype.intrinsic ==
            ScalarType.Intrinsic.INTEGER)
    assert (symbol.shape[1].upper.datatype.precision ==
            ScalarType.Precision.SINGLE)
    assert symbol.initial_value is None

    new_symbol.initial_value = BinaryOperation.create(
        BinaryOperation.Operator.ADD, Reference(nelem), Reference(nelem))
    new_new_symbol = new_symbol.copy()
    assert isinstance(new_new_symbol.initial_value, BinaryOperation)
    assert new_symbol.initial_value is not new_new_symbol.initial_value
    for child_idx in [0, 1]:
        # References must be new.
        assert (new_new_symbol.initial_value.children[child_idx] is not
                new_symbol.initial_value.children[child_idx])
        # Symbols referred to are unchanged.
        assert new_new_symbol.initial_value.children[child_idx].symbol is nelem


def test_datasymbol_copy_properties():
    '''Test that the DataSymbol copy_properties method works as expected.'''
    array_type = ArrayType(ScalarType.real_single_type(), [1, 2])
    symbol = DataSymbol("myname", array_type, initial_value=None,
                        interface=ArgumentInterface(
                            ArgumentInterface.Access.READWRITE))

    # Check an exception is raised if an incorrect argument is passed in
    with pytest.raises(TypeError) as excinfo:
        symbol.copy_properties(None)
    assert ("Argument should be of type 'DataSymbol' but found 'NoneType'."
            "") in str(excinfo.value)

    new_symbol = DataSymbol("other_name", ScalarType.integer_single_type(),
                            initial_value=7)

    # Copy properties excluding the interface.
    symbol.copy_properties(new_symbol, exclude_interface=True)

    assert symbol.name == "myname"
    assert symbol.datatype.intrinsic == ScalarType.Intrinsic.INTEGER
    assert symbol.datatype.precision == ScalarType.Precision.SINGLE
    # Interface should be unchanged.
    assert not symbol.is_automatic
    assert isinstance(symbol.initial_value, Literal)
    assert symbol.initial_value.value == "7"
    assert (symbol.initial_value.datatype.intrinsic ==
            symbol.datatype.intrinsic)
    assert (symbol.initial_value.datatype.precision ==
            symbol.datatype.precision)
    # Repeat but this time include the interface.
    symbol.copy_properties(new_symbol)
    assert symbol.is_automatic


def test_datasymbol_resolve_type(monkeypatch):
    ''' Test the datasymbol resolve_type method '''
    symbola = DataSymbol('a', ScalarType.integer_single_type())
    new_sym = symbola.resolve_type()
    # For a DataSymbol (unlike a Symbol), resolve_type should always
    # return the object on which it was called.
    assert new_sym is symbola
    module = ContainerSymbol("dummy_module")
    symbolb = DataSymbol('b', visibility=Symbol.Visibility.PRIVATE,
                         datatype=UnresolvedType(),
                         interface=ImportInterface(module))
    # Monkeypatch the get_external_symbol() method so that it just returns
    # a new DataSymbol
    monkeypatch.setattr(symbolb, "get_external_symbol",
                        lambda: DataSymbol(
                            "b", ScalarType.integer_single_type()))
    new_sym = symbolb.resolve_type()
    assert new_sym is symbolb
    assert new_sym.datatype == ScalarType.integer_single_type()
    assert new_sym.visibility == Symbol.Visibility.PRIVATE
    assert isinstance(new_sym.interface, ImportInterface)


def test_datasymbol_shape():
    ''' Test that shape returns [] if the symbol is a scalar.'''
    data_symbol = DataSymbol("a", ScalarType.real4_type())
    assert data_symbol.shape == []


def test_datasymbol_str():
    '''Test that the DataSymbol __str__ method returns the expected string'''
    data_symbol = DataSymbol("a", ScalarType.integer4_type(), initial_value=3)
    assert (data_symbol.__str__() ==
            "a: DataSymbol<Scalar<INTEGER, 4>, Automatic, initial_value="
            "Literal[value:'3', Scalar<INTEGER, 4>]>")


def test_datasymbol_replace_symbols_using():
    '''
    Test that replace_symbols_using() updates symbols within the definition
    of a DataSymbol.

    '''
    kind = DataSymbol("i_def", ScalarType.integer_single_type())
    rkind = DataSymbol("r_def", ScalarType.integer_single_type())
    int_kind_type = ScalarType(ScalarType.Intrinsic.INTEGER, Reference(kind))
    real_kind_type = ScalarType(ScalarType.Intrinsic.REAL, Reference(rkind))
    istart = DataSymbol("start", ScalarType.integer_single_type())
    istop = DataSymbol("stop", ScalarType.integer_single_type())
    atype = ArrayType(real_kind_type, [(Reference(istart), Reference(istop)),
                                       (Reference(istart), Reference(istop)),
                                       (Literal("2", int_kind_type),
                                        ArrayType.Extent.ATTRIBUTE)])
    sym3 = DataSymbol("c", atype,
                      initial_value=Literal("1", int_kind_type))
    table = SymbolTable()
    new_kind = kind.copy()
    table.add(new_kind)
    new_rkind = rkind.copy()
    table.add(new_rkind)
    new_start = istart.copy()
    table.add(new_start)
    new_stop = istop.copy()
    table.add(new_stop)
    sym3.replace_symbols_using(table)
    assert sym3.datatype.precision.symbol is new_rkind
    assert sym3.initial_value.datatype.precision.symbol is new_kind
    for dim in sym3.datatype.shape[:-1]:
        assert dim.lower.symbol is new_start
        assert dim.upper.symbol is new_stop
    # Check when the array shape is an Extent rather than a Node.
    atype2 = ArrayType(int_kind_type, [ArrayType.Extent.ATTRIBUTE])
    sym4 = DataSymbol("d", atype2)
    sym4.replace_symbols_using(table)
    assert sym4.datatype.precision.symbol is new_kind


@pytest.mark.parametrize("unsupported", [False, True])
def test_datasymbol_replace_symbols_once(unsupported):
    '''Bounds in both array and partial datatypes are substituted once.'''
    old, new, other = [DataSymbol(name, ScalarType.integer_type())
                       for name in ("old", "new", "other")]
    datatype = ArrayType(ScalarType.real_type(),
                         [(Reference(old), Reference(old))])
    if unsupported:
        datatype = UnsupportedFortranType(
            "real, pointer :: array(:)", partial_datatype=datatype)
    symbol = DataSymbol("array", datatype)

    # Chained replacements expose a second traversal: 'old' must become
    # 'new', without subsequently becoming 'other'.
    symbol.replace_symbols_using({old: new, new: other})

    assert symbol.shape[0].lower.symbol is new
    assert symbol.shape[0].upper.symbol is new


def test_datasymbol_get_all_accessed_symbols():
    '''
    Test that the get_all_accessed_symbols() specialisation for this class
    checks the initialisation expression.

    '''
    kind = DataSymbol("i_def", ScalarType.integer_single_type())
    int_kind_type = ScalarType(ScalarType.Intrinsic.INTEGER, Reference(kind))
    sym3 = DataSymbol("c", ScalarType.real_single_type(),
                      initial_value=Literal("1", int_kind_type))
    dependent_symbols = sym3.get_all_accessed_symbols()
    assert kind in dependent_symbols


def test_datasymbol_get_bounds():
    '''
    Tests for the get_bounds() method.
    '''
    one = Literal("1", ScalarType.integer_single_type())
    istart = DataSymbol("start", ScalarType.integer_single_type())
    istop = DataSymbol("stop", ScalarType.integer_single_type())
    atype = ArrayType(ScalarType.integer_single_type(),
                      [(Reference(istart), Reference(istop)),
                       Reference(istop),
                       ArrayType.ArrayBounds(
                           lower=one.copy(),
                           upper=ArrayType.Extent.ATTRIBUTE)])
    sym3 = DataSymbol("c", atype, initial_value=one)
    # Lower and upper bounds are references.
    lbnd, ubnd = sym3.get_bounds(0)
    assert isinstance(lbnd, Reference)
    assert isinstance(ubnd, Reference)
    assert lbnd.symbol is istart
    assert ubnd.symbol is istop
    # Only upper bound specified; lower defaults to unity.
    lbnd1, ubnd1 = sym3.get_bounds(1)
    assert isinstance(lbnd1, Literal)
    assert lbnd1.value == "1"
    assert ubnd1.symbol is istop
    # No upper bound information (assumed-size)
    lbnd2, ubnd2 = sym3.get_bounds(2)
    assert isinstance(lbnd2, Literal)
    assert isinstance(ubnd2, IntrinsicCall)
    with pytest.raises(IndexError) as err:
        sym3.get_bounds(3)
    assert ("DataSymbol 'c' has 3 dimensions but bounds for (0-indexed) "
            "dimension 3 requested" in str(err.value))


def test_datasymbol_get_bounds_assumed_size():
    '''
    Test get_bounds when we don't have bounds information.

    '''
    atype = ArrayType(ScalarType.integer_single_type(),
                      [ArrayType.Extent.ATTRIBUTE])
    sym = DataSymbol("c", atype)
    lbnd, ubnd = sym.get_bounds(0)
    assert isinstance(lbnd, IntrinsicCall)
    assert lbnd.intrinsic == IntrinsicCall.Intrinsic.LBOUND
    assert isinstance(ubnd, IntrinsicCall)
    assert ubnd.intrinsic == IntrinsicCall.Intrinsic.UBOUND


def test_datasymbol_get_bounds_unsupported_type():
    '''
    Test get_bounds for a symbol of UnsupportedFortranType but with a
    partial datatype.

    '''
    atype = ArrayType(ScalarType.integer_single_type(),
                      [ArrayType.Extent.ATTRIBUTE])
    utype = UnsupportedFortranType("integer, dimension(:), pointer :: var",
                                   partial_datatype=atype)
    sym = DataSymbol("c", utype)
    lbnd, ubnd = sym.get_bounds(0)
    assert isinstance(lbnd, IntrinsicCall)
    assert lbnd.intrinsic == IntrinsicCall.Intrinsic.LBOUND
    assert isinstance(ubnd, IntrinsicCall)
    assert ubnd.intrinsic == IntrinsicCall.Intrinsic.UBOUND
