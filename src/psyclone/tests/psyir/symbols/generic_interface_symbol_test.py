# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains pytest tests for GenericInterfaceSymbol.'''

import pytest

from psyclone.psyir.nodes import Reference
from psyclone.psyir.symbols import (
    AutomaticInterface,
    ContainerSymbol,
    DataSymbol,
    DataTypeSymbol,
    GenericInterfaceSymbol,
    ImportInterface,
    RoutineSymbol,
    ScalarType,
    Symbol,
    SymbolTable,
    UnresolvedInterface,
    UnresolvedType,
)


def test_gis_constructor():
    '''
    Test that a GenericInterfaceSymbol can be constructed and that the
    expected errors are raised if an incorrect argument is provided.

    '''
    with pytest.raises(ValueError) as err:
        _ = GenericInterfaceSymbol("beech", [])
    assert ("A GenericInterfaceSymbol requires a list of RoutineSymbols but "
            "none were provided." in str(err.value))
    with pytest.raises(TypeError) as err:
        _ = GenericInterfaceSymbol("oak", "sycamore")
    assert ("requires a list of tuples describing its member routines but "
            "got: 'sycamore'" in str(err.value))
    acorn = RoutineSymbol("acorn")
    with pytest.raises(TypeError) as err:
        _ = GenericInterfaceSymbol("oak", [acorn, "sycamore"])
    assert ("GenericInterfaceSymbol ('oak') requires a list of tuples but "
            "got: 'RoutineSymbol'" in str(err.value))
    with pytest.raises(TypeError) as err:
        _ = GenericInterfaceSymbol("oak", [(acorn, False),
                                           (acorn, False, False)])
    assert ("Each tuple used to define a routine within the "
            "GenericInterfaceSymbol 'oak' must consist of a RoutineSymbol and "
            "a bool but got: ['RoutineSymbol', 'bool', 'bool']" in
            str(err.value))
    oak = GenericInterfaceSymbol("oak", [(acorn, False)])
    assert len(oak.routines) == 1
    assert oak.routines[0].symbol is acorn
    assert oak.routines[0].from_container is False
    assert oak.container_routines == []
    assert oak.external_routines == [acorn]
    nut = RoutineSymbol("nut")
    oak.routines.append(GenericInterfaceSymbol.RoutineInfo(nut, True))
    assert oak.container_routines == [nut]


def test_gis_is_pure():
    '''
    Test that the is_pure() property correctly picks up the value from
    the RoutineSymbols within the definition of the interface.
    '''
    acorn = RoutineSymbol("acorn", is_pure=True)
    oak = GenericInterfaceSymbol("oak", [(acorn, False)])
    assert oak.is_pure
    acorn.is_pure = False
    assert not oak.is_pure
    oak._routines = []
    assert oak.is_pure is None


def test_gis_is_elemental():
    '''
    Test that the is_elemental() property picks up the value from the
    RoutineSymbols within the interface.
    '''
    acorn = RoutineSymbol("acorn", is_elemental=True)
    oak = GenericInterfaceSymbol("oak", [(acorn, False)])
    assert oak.is_elemental
    acorn.is_elemental = False
    assert not oak.is_elemental
    oak._routines = []
    assert oak.is_elemental is None


def test_gis_specialise():
    '''
    Specialise a generic symbol into a GenericInterfaceSymbol.

    '''
    # Specialise symbols without routines
    symbol = Symbol("no_routines")
    symbol.specialise(GenericInterfaceSymbol)
    assert symbol.routines == []  # It now has a routines attribute

    symbol = Symbol("has_routines")
    impl1 = RoutineSymbol("impl1")
    impl2 = RoutineSymbol("impl2")
    symbol.specialise(GenericInterfaceSymbol,
                      routines=[(impl1, True), (impl2, False)])
    assert symbol.routines[0].symbol is impl1
    assert symbol.routines[0].from_container is True
    assert symbol.routines[1].symbol is impl2
    assert symbol.routines[1].from_container is False


def test_gis_typedsymbol_keywords_rejected():
    '''
    Test that certain keyword arguments to the constructor are rejected
    (because the associated properties are computed dynamically from the
    RoutineSymbols that the GenericInterfaceSymbol contains.
    TypedSymbol constructor).
    '''
    with pytest.raises(ValueError) as err:
        _ = GenericInterfaceSymbol("walnut", [(RoutineSymbol("nut"), True)],
                                   datatype=ScalarType.integer_type())
    assert ("'datatype' property of GenericInterfaceSymbol cannot be supplied "
            "to the constructor" in str(err.value))
    with pytest.raises(ValueError) as err:
        _ = GenericInterfaceSymbol("walnut", [(RoutineSymbol("nut"), True)],
                                   is_pure=True)
    assert ("'is_pure' property of GenericInterfaceSymbol cannot be supplied "
            "to the constructor" in str(err.value))
    with pytest.raises(ValueError) as err:
        _ = GenericInterfaceSymbol("walnut", [(RoutineSymbol("nut"), True)],
                                   is_elemental=True)
    assert ("'is_elemental' property of GenericInterfaceSymbol cannot be "
            "supplied to the constructor" in str(err.value))


def test_gis_str():
    '''
    Test the __str__ method of GenericInterfaceSymbol.
    '''
    ash = RoutineSymbol("ash")
    holly = RoutineSymbol("holly")
    coppice = GenericInterfaceSymbol("coppice", [(ash, True), (holly, False)])
    assert str(coppice) == ("coppice: GenericInterfaceSymbol<UnresolvedType, "
                            "routines=['ash', 'holly']>")


def test_gis_copy():
    '''
    Test the copy() method of GenericInterfaceSymbol.
    '''
    ash = RoutineSymbol("ash")
    holly = RoutineSymbol("holly")
    coppice = GenericInterfaceSymbol("coppice", [(ash, True), (holly, False)])
    spinney = coppice.copy()
    assert isinstance(spinney, GenericInterfaceSymbol)
    assert spinney is not coppice
    assert len(spinney.routines) == 2
    # The list of routines should be a copy.
    assert spinney.routines is not coppice.routines
    # The Routine objects themselves should be unchanged.
    rsyms = [item.symbol for item in spinney.routines]
    assert ash in rsyms
    assert holly in rsyms

    # Test that the preceding comment is copied correctly.
    coppice.preceding_comment = "Here is my preceding comment"
    spinney = coppice.copy()
    assert spinney.preceding_comment == "Here is my preceding comment"


def test_gis_copy_properties():
    '''
    Test the copy_properties() method of GenericInterfaceSymbol.
    '''
    ash = RoutineSymbol("ash")
    holly = RoutineSymbol("holly")
    coppice = GenericInterfaceSymbol("coppice", [(ash, True), (holly, False)])
    oak = RoutineSymbol("oak")
    new_sym = GenericInterfaceSymbol("spinney", [(oak, True)],
                                     interface=UnresolvedInterface())
    new_sym.copy_properties(coppice)
    assert ([info.symbol.name for info in new_sym.routines] ==
            [info.symbol.name for info in coppice.routines])
    # Check that if the interface symbol has an import interface then so do
    # its constituent RoutineSymbols.
    csym = ContainerSymbol("woodland")
    coppice2 = GenericInterfaceSymbol("coppice2", [(ash, True)],
                                      interface=ImportInterface(csym))
    # Check that we can exclude copying interface properties.
    new_sym.copy_properties(coppice2, exclude_interface=True)
    assert isinstance(new_sym.interface, AutomaticInterface)
    # Repeat but include the interface properties.
    new_sym.copy_properties(coppice2, exclude_interface=False)
    for info in new_sym.routines:
        assert info.symbol.interface.container_symbol is csym


@pytest.mark.parametrize("table", [None, SymbolTable()])
def test_gis_replace_symbols_using(table):
    '''Test that replace_symbols_using() correctly updates symbols referred
    to by a GenericInterfaceSymbol.

    '''
    ash = RoutineSymbol("ash")
    holly = RoutineSymbol("holly")
    birch = RoutineSymbol("birch")
    coppice = GenericInterfaceSymbol("coppice", [(ash, True), (holly, False),
                                                 (birch, True)])
    for rinfo in coppice.routines:
        assert rinfo.symbol in [ash, holly, birch]
    ashling = ash.copy()

    # Test when the replacement symbol is currently just a Symbol. It should
    # be converted into a RoutineSymbol (in place).
    old_birch = birch
    birch = Symbol("birch")
    if table is not None:
        table.add(ashling)
        table.add(birch)
        coppice.replace_symbols_using(table)
    else:
        coppice.replace_symbols_using({ash: ashling, old_birch: birch})
    for rinfo in coppice.routines:
        assert rinfo.symbol in [ashling, holly, birch]
        assert isinstance(rinfo.symbol, RoutineSymbol)
    newholly = holly.copy()
    if table is not None:
        table.add(newholly)
        coppice.replace_symbols_using(table)
    else:
        coppice.replace_symbols_using({holly: newholly})
    for rinfo in coppice.routines:
        assert rinfo.symbol in [ashling, newholly, birch]


@pytest.mark.parametrize("derived_type", [False, True])
def test_gis_replace_symbols_import_and_computed_type(derived_type):
    '''Update an interface's own import and routine references without
    mutating the datatype belonging to a constituent routine.
    '''
    container = ContainerSymbol("source")
    new_container = container.copy()
    if derived_type:
        dependency = DataTypeSymbol("result_type", UnresolvedType())
        datatype = dependency
    else:
        dependency = DataSymbol("kind", ScalarType.integer_type())
        datatype = ScalarType(ScalarType.Intrinsic.REAL, Reference(dependency))
    replacement = dependency.copy()
    # Construct the routines with a shared datatype to expose accidental
    # mutation through the interface's computed datatype.
    routine = RoutineSymbol("specific", datatype=datatype)
    new_routine = RoutineSymbol("specific", datatype=datatype)
    interface = GenericInterfaceSymbol(
        "generic", [(routine, True)],
        interface=ImportInterface(container, orig_name="original"))

    interface.replace_symbols_using({container: new_container,
                                     dependency: replacement,
                                     routine: new_routine})

    assert interface.interface.container_symbol is new_container
    assert interface.interface.orig_name == "original"
    assert interface.routines[0].symbol is new_routine
    # The interface derives its type from the replacement routine and must
    # neither cache that type nor replace symbols inside the shared datatype.
    assert interface.datatype is new_routine.datatype
    assert interface._datatype is None
    if derived_type:
        assert routine.datatype is dependency
        assert new_routine.datatype is dependency
    else:
        assert routine.datatype.precision.symbol is dependency
        assert new_routine.datatype.precision.symbol is dependency


def test_gis_get_all_accessed_symbols():
    '''Tests for the get_all_accessed_symbols() method.'''
    ash = RoutineSymbol("ash")
    holly = RoutineSymbol("holly")
    birch = RoutineSymbol("birch")
    coppice = GenericInterfaceSymbol("coppice", [(ash, True), (holly, False),
                                                 (birch, True)])
    dependent_symbols = coppice.get_all_accessed_symbols()
    assert ash in dependent_symbols
    assert holly in dependent_symbols
    assert birch in dependent_symbols
