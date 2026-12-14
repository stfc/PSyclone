# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Module containing pytest tests for the TypeGuard node. '''

import pytest

from psyclone.core import AccessType, Signature
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.nodes import Reference, Routine, Schedule, TypeGuard
from psyclone.psyir.symbols import (
    DataTypeSymbol,
    ScalarType,
    SymbolTable,
    UnresolvedInterface,
    UnresolvedType,
)


def test_typeguard_init():
    '''Tests the constructor, getters/setters, and Schedule rejection of a
    TypeGuard.'''
    dt_sym = DataTypeSymbol("my_type", UnresolvedType())
    typg = TypeGuard(TypeGuard.TypeGuardType.CLASS_IS, dt_sym)

    assert typg.comparison_type is dt_sym
    assert typg.type_guard_type == TypeGuard.TypeGuardType.CLASS_IS

    # Switching between TYPE_IS and CLASS_IS is allowed with a comparison_type.
    typg.type_guard_type = TypeGuard.TypeGuardType.TYPE_IS
    assert typg.type_guard_type == TypeGuard.TypeGuardType.TYPE_IS

    # Invalid types raise TypeError.
    with pytest.raises(
        TypeError, match="A TypeGuard needs a TypeGuardType as the "
                         "type_guard_type but '123' was provided."):
        _ = TypeGuard(123, None)

    with pytest.raises(
        TypeError, match="A TypeGuard needs a DataTypeSymbol, DataType "
                         "or None as the comparison type but '123' was "
                         "provided"):
        typg.comparison_type = 123

    with pytest.raises(
        TypeError, match="A TypeGuard needs a TypeGuardType as the "
                         "type_guard_type but '123' was provided."):
        typg.type_guard_type = 123

    # Mismatched type_guard_type / comparison_type raise ValueError.
    with pytest.raises(
        ValueError, match="A 'CLASS_IS' TypeGuard requires a DataTypeSymbol "
                          "or DataType as comparison_type, not None."):
        _ = TypeGuard(TypeGuard.TypeGuardType.CLASS_IS, None)

    with pytest.raises(
        ValueError, match="A 'TYPE_IS' TypeGuard requires a DataTypeSymbol "
                          "or DataType as comparison_type, not None."):
        _ = TypeGuard(TypeGuard.TypeGuardType.TYPE_IS, None)

    with pytest.raises(
        ValueError, match="A CLASS_DEFAULT TypeGuard must have a "
                          "comparison_type of None, but .* was provided."):
        _ = TypeGuard(TypeGuard.TypeGuardType.CLASS_DEFAULT, dt_sym)

    with pytest.raises(
        ValueError, match="A 'TYPE_IS' TypeGuard requires a DataTypeSymbol "
                          "or DataType as comparison_type, not None."):
        typg.comparison_type = None

    with pytest.raises(
        ValueError, match="Cannot set type_guard_type to CLASS_DEFAULT when "
                          "comparison_type is .* \\(expected None\\)."):
        typg.type_guard_type = TypeGuard.TypeGuardType.CLASS_DEFAULT

    default_tg = TypeGuard(TypeGuard.TypeGuardType.CLASS_DEFAULT, None)
    assert default_tg.comparison_type is None
    assert default_tg.type_guard_type == TypeGuard.TypeGuardType.CLASS_DEFAULT

    with pytest.raises(
        ValueError, match="A CLASS_DEFAULT TypeGuard must have a "
                          "comparison_type of None, but .* was provided."):
        default_tg.comparison_type = ScalarType.integer_type()

    with pytest.raises(
        ValueError, match="Cannot set type_guard_type to 'TYPE_IS' when "
                          "comparison_type is None."):
        default_tg.type_guard_type = TypeGuard.TypeGuardType.TYPE_IS

    with pytest.raises(
        InternalError, match="TypeGuard malformed or incomplete. It should "
                             "have 1 child but found 0."):
        _ = typg.body

    # A TypeGuard cannot be added directly to a Schedule (not a Statement).
    sched = Schedule()
    with pytest.raises(
        GenerationError,
        match="Item 'TypeGuard' can't be child 0 of 'Schedule'.",
    ):
        sched.addchild(default_tg)


def test_typeguard_create():
    '''Tests the create method of the TypeGuard class.'''

    with pytest.raises(
        GenerationError, match="children argument in create method of "
                               "TypeGuard class should be a list but found "
                               "'int'."):
        _ = TypeGuard.create(None, None, 123)

    typg = TypeGuard.create(TypeGuard.TypeGuardType.CLASS_DEFAULT,
                            None, [])

    assert typg.comparison_type is None
    assert typg.type_guard_type == TypeGuard.TypeGuardType.CLASS_DEFAULT
    assert isinstance(typg.children[0], Schedule)
    assert len(typg.children[0].children) == 0


def test_typeguard_str():
    ''' Tests the __str__ method of the TypeGuard class.'''

    typg = TypeGuard.create(TypeGuard.TypeGuardType.CLASS_DEFAULT,
                            None, [])

    correct = """TypeGuard[class default][]
Schedule:
End Schedule
End TypeGuard"""
    assert correct == str(typg)


def test_typeguard_reference_accesses(fortran_reader):
    ''' Tests the reference accesses method of the TypeGuard class.'''
    code = """subroutine test(a)
    class(*), allocatable :: a
    integer :: i, j

    select type(a)
        type is(integer)
            i = 1
            j = i + 1
    end select
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)

    typeguard = psyir.walk(TypeGuard)[0]
    i_sig, _ = (typeguard.children[0].children[0].lhs.
                get_signature_and_indices())
    j_sig, _ = (typeguard.children[0].children[1].lhs.
                get_signature_and_indices())

    ref_accesses = typeguard.reference_accesses()
    assert len(ref_accesses) == 2
    assert ref_accesses[i_sig].is_read()
    assert ref_accesses[i_sig].is_written()
    assert not ref_accesses[j_sig].is_read()
    assert ref_accesses[j_sig].is_written()

    # Check that references inside the comparison_type are also correctly
    # found.
    code = """subroutine test(a)
    integer, parameter :: wp = 8
    class(*), allocatable :: a
    integer :: i, j

    select type(a)
        type is(integer(wp))
            i = 1
            j = i + 1
    end select
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)

    typeguard = psyir.walk(TypeGuard)[0]
    wp_sig = Signature("wp")
    i_sig, _ = (typeguard.children[0].children[0].lhs.
                get_signature_and_indices())
    j_sig, _ = (typeguard.children[0].children[1].lhs.
                get_signature_and_indices())

    ref_accesses = typeguard.reference_accesses()
    assert len(ref_accesses) == 3
    assert ref_accesses[wp_sig][0].access_type == AccessType.CONSTANT
    assert ref_accesses[i_sig].is_read()
    assert ref_accesses[i_sig].is_written()
    assert not ref_accesses[j_sig].is_read()
    assert ref_accesses[j_sig].is_written()

    # Check that a DataTypeSymbol comparison_type is recorded as a CONSTANT
    # access.
    code = """subroutine test(a)
    use some_mod, only: my_type
    class(*), allocatable :: a
    integer :: i

    select type(a)
        class is(my_type)
            i = 1
    end select
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    typeguard = psyir.walk(TypeGuard)[0]
    ref_accesses = typeguard.reference_accesses()
    assert len(ref_accesses) == 2
    assert (ref_accesses[Signature("my_type")][0].access_type ==
            AccessType.CONSTANT)
    assert ref_accesses[Signature("i")].is_written()


@pytest.mark.parametrize("table", [None, SymbolTable()])
def test_type_guard_replace_symbols_using(fortran_reader, table):
    '''Test the replace_symbols_using() method of TypeGuard.'''

    # Test the code path when there is a DataTypeSymbol
    code = """subroutine test(a)
    use some_mod, only: test_type
    class(*), allocatable :: a
    integer :: i, j

    select type(a)
        type is(test_type)
            i = 1
            j = i + 1
    end select
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    type_guard = psyir.walk(TypeGuard)[0]
    assert type_guard.comparison_type.name == "test_type"
    # Create a replacement symbol.
    new_tt = DataTypeSymbol("test_type", datatype=UnresolvedType(),
                            interface=UnresolvedInterface())
    assert type_guard.comparison_type is not new_tt
    if table is not None:
        # Test nothing bad happens if no replacement is in the table.
        type_guard.replace_symbols_using(table)
        assert type_guard.comparison_type is not new_tt
        table.add(new_tt)
        type_guard.replace_symbols_using(table)
    else:
        type_guard.replace_symbols_using({type_guard.comparison_type: new_tt})
    # Comparison Type should have been updated.
    assert type_guard.comparison_type is new_tt

    # Test the code path when there is a DataType containing some Symbols
    code = """subroutine test(a)
    use some_mod, only: wp
    class(*), allocatable :: a
    integer :: i

    select type(a)
       type is(integer(wp))
         i = 1
    end select
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    type_guard = psyir.walk(TypeGuard)[0]
    assert isinstance(type_guard.comparison_type.precision, Reference)
    assert type_guard.comparison_type.precision.name == "wp"
    # Create a replacement symbol.
    new_wp = DataTypeSymbol("wp", datatype=UnresolvedType(),
                            interface=UnresolvedInterface())
    assert type_guard.comparison_type.precision.symbol is not new_wp
    if table is not None:
        # Test nothing bad happens if no replacement is in the table.
        type_guard.replace_symbols_using(table)
        assert type_guard.comparison_type is not new_wp
        table.add(new_wp)
        type_guard.replace_symbols_using(table)
    else:
        type_guard.replace_symbols_using(
            {type_guard.comparison_type.precision.symbol: new_wp}
        )
    # Comparison Type should have been updated.
    assert type_guard.comparison_type.precision.symbol is new_wp


def test_type_guard_eq(fortran_reader):
    '''Test the equality functionality of TypeGuard.'''
    code = """subroutine test(a)

    use some_mod, only: test_type, tt2
    class(*), allocatable :: a

    select type(a)
        type is(test_type)
        type is(test_type)
        type is(tt2)
        class is(test_type)
        class default
    end select
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)
    type_guards = psyir.walk(TypeGuard)

    # Only the first two type guards should be equal.
    assert type_guards[0] == type_guards[1]
    assert type_guards[0] != type_guards[2]
    assert type_guards[0] != type_guards[3]
    assert type_guards[0] != type_guards[4]


def test_typeguard_get_all_accessed_symbols(fortran_reader):
    '''Test the get_all_accessed_symbols functionality of TypeGuard.'''
    code = """subroutine test(a)
    use some_mod, only: wp
    class(*), allocatable :: a
    integer :: i

    select type(a)
       type is(integer(wp))
         i = 1
    end select
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)

    typeguard = psyir.walk(TypeGuard)[0]
    symbols = typeguard.get_all_accessed_symbols()

    assert len(symbols) == 2
    assert psyir.children[0].symbol_table.lookup("i") in symbols
    assert psyir.children[0].symbol_table.lookup("wp") in symbols

    # Check that a DataTypeSymbol comparison_type itself is included.
    code = """subroutine test(a)
    type :: my_type
      integer :: x
    end type my_type
    class(*), allocatable :: a
    integer :: i

    select type(a)
       type is(my_type)
         i = 1
    end select
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    typeguard = psyir.walk(TypeGuard)[0]
    symbols = typeguard.get_all_accessed_symbols()
    assert len(symbols) == 2
    assert psyir.children[0].symbol_table.lookup("i") in symbols
    assert psyir.children[0].symbol_table.lookup("my_type") in symbols


def test_typeguard_copy(fortran_reader, fortran_writer):
    '''Test the refine_copy behaviour is correct for TypeGuard.'''
    code = """subroutine test(a)
    integer, parameter :: wp = 8
    class(*), allocatable :: a
    integer :: i

    select type(a)
       type is(integer(wp))
         i = 1
    end select
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)

    original_tg = psyir.walk(TypeGuard)[0]

    copy_psyir = psyir.copy()
    copy_tg = copy_psyir.walk(TypeGuard)[0]

    # Change wp to x_wp in the original.
    routine = psyir.children[0]
    routine.symbol_table.rename_symbol(routine.symbol_table.lookup("wp"),
                                       "x_wp")
    assert original_tg.comparison_type.precision.name == "x_wp"
    assert copy_tg.comparison_type.precision.name == "wp"

    # Rename wp in the copy.
    routine = copy_psyir.children[0]
    routine.symbol_table.rename_symbol(routine.symbol_table.lookup("wp"),
                                       "z_wp")
    assert original_tg.comparison_type.precision.name == "x_wp"
    assert copy_tg.comparison_type.precision.name == "z_wp"

    correct = """subroutine test(a)
  class(*), allocatable :: a
  integer :: i
  integer, parameter :: z_wp = 8

  select type(a)
    type is(integer(kind=z_wp))
      i = 1
  end select

end subroutine test"""
    assert correct in fortran_writer(copy_psyir)

    # Copying a Routine that references a module-level DataTypeSymbol must
    # preserve identity with the module's DataTypeSymbol rather than creating
    # a detached copy.
    code = """module my_mod
    type :: my_type
      integer :: x
    end type my_type
    contains
    subroutine test(a)
      class(*), allocatable :: a
      integer :: i

      select type(a)
        class is(my_type)
          i = 1
      end select
    end subroutine test
    end module my_mod"""
    psyir = fortran_reader.psyir_from_source(code)
    mod_sym = psyir.children[0].symbol_table.lookup("my_type")
    routine = psyir.walk(Routine)[0]
    routine_copy = routine.copy()
    copy_tg = routine_copy.walk(TypeGuard)[0]
    assert copy_tg.comparison_type is mod_sym
