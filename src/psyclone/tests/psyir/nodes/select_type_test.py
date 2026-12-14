# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Module containing pytest tests for the SelectType node. '''

import pytest

from psyclone.core import AccessType
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.nodes import Assignment, Reference, SelectType
from psyclone.psyir.symbols import DataSymbol, ScalarType


def test_select_type_create():
    '''Tests the create method of the SelectType class.'''
    with pytest.raises(
        GenerationError, match="typeguards argument in create method of "
                               "SelectType class should be a list but found "
                               "'int'."):
        _ = SelectType.create(None, 123)

    sym = DataSymbol("a", ScalarType.integer_type())
    ref = Reference(sym)
    selt = SelectType.create(ref, [])

    assert len(selt.children) == 1
    assert selt.children[0] is ref

    # Incomplete SelectType raises InternalError when accessing selector.
    incomplete = SelectType()
    with pytest.raises(
        InternalError,
        match="SelectType malformed or incomplete. It should have at least "
              "1 child but found 0.",
    ):
        _ = incomplete.selector


def test_select_type_str(fortran_reader):
    '''Tests the __str__ method of the SelectType class.'''

    code = """subroutine test(a)
    class(*), allocatable :: a
    integer :: i, j

    select type(a)
        type is(integer)
            i = 1
    end select
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)
    selt = psyir.walk(SelectType)[0]
    correct = """SelectType[Reference[name:'a']]
TypeGuard[type is][Scalar<INTEGER, UNDEFINED>]
Schedule:
Assignment[]
Reference[name:'i']Literal[value:'1', Scalar<INTEGER, UNDEFINED>]
End Schedule
End TypeGuard
End SelectType"""
    assert correct == str(selt)


def test_select_type_selector_and_typeguards(fortran_reader):
    '''Tests the selector and typeguards properties of the SelectType class.'''

    code = """subroutine test(a)
    class(*), allocatable :: a
    integer :: i, j

    select type(a)
        type is(integer)
            i = 1
        class default
            i = 2
    end select
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)
    selt = psyir.walk(SelectType)[0]
    assert selt.selector is selt.children[0]
    assert selt.typeguards == [selt.children[1], selt.children[2]]


def test_select_type_reference_accesses(fortran_reader):
    '''Tests the reference_accesses method and selector inquiry semantics of
    the SelectType class.'''
    code = """subroutine test(a)
    class(*), allocatable :: a
    integer :: i, j

    select type(a)
        type is(integer)
            i = 1
        type is(real)
            j = i + 1
    end select
    end subroutine"""

    psyir = fortran_reader.psyir_from_source(code)

    selt = psyir.walk(SelectType)[0]
    refs = psyir.walk(Reference)
    a_sig, _ = refs[0].get_signature_and_indices()
    i_sig, _ = refs[1].get_signature_and_indices()
    j_sig, _ = refs[2].get_signature_and_indices()
    # Selector reference is inquiry-only (neither read nor write).
    assert not selt.selector.is_read
    assert not selt.selector.is_write
    sel_accesses = selt.selector.reference_accesses()
    assert sel_accesses[a_sig][0].access_type == AccessType.INQUIRY

    ref_accesses = selt.reference_accesses()
    assert len(ref_accesses) == 3
    assert ref_accesses[a_sig][0].access_type == AccessType.INQUIRY
    assert ref_accesses[i_sig].is_read()
    assert ref_accesses[i_sig].is_written()
    assert not ref_accesses[j_sig].is_read()
    assert ref_accesses[j_sig].is_written()


def test_select_type_next_and_previous_accesses(fortran_reader):
    '''Tests next_accesses and previous_accesses on SelectType, ensuring
    branch accesses are tracked while the inquiry-only selector is ignored.'''
    code = """subroutine test(a, b)
    class(*), allocatable :: a, b
    integer :: i, j

    i = 0
    j = 0
    select type(a)
        type is(integer)
            i = 1
        type is(real)
            j = 2
    end select
    i = i + 1
    j = j + 1
    end subroutine test"""

    psyir = fortran_reader.psyir_from_source(code)
    selt = psyir.walk(SelectType)[0]
    assigns = psyir.walk(Assignment)

    next_acc = selt.next_accesses()
    assert len(next_acc) == 4
    assert assigns[4].lhs in next_acc
    assert assigns[4].rhs.children[0] in next_acc
    assert assigns[5].lhs in next_acc
    assert assigns[5].rhs.children[0] in next_acc

    prev_acc = selt.previous_accesses()
    assert len(prev_acc) == 2
    assert assigns[0].lhs in prev_acc
    assert assigns[1].lhs in prev_acc
