# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains the pytest test battery for the various OpenACC
 Directive Clause nodes.'''

import pytest

from psyclone.errors import GenerationError
from psyclone.psyir.nodes import (
    ACCAsyncQueueClause,
    ACCCopyClause,
    ACCCopyInClause,
    ACCCopyOutClause,
    ACCCreateClause,
    ACCDeleteClause,
    Literal,
    Reference,
    Return,
)
from psyclone.psyir.symbols import DataSymbol, ScalarType, Symbol


def test_acc_async_queue_clause():
    '''
    Tests for the ACCAsyncQueueClause class.
    '''
    clause = ACCAsyncQueueClause()
    # By default, there is no queue specified by the clause.
    assert clause.queue is None
    # The clause is only permitted to have a single child which must be
    # a DataNode.
    with pytest.raises(GenerationError) as err:
        clause.addchild(Return())
    assert ("Item 'Return' can't be child 0 of 'ACCAsyncQueueClause'"
            in str(err.value))
    sym = Symbol("some_value")
    clause.addchild(Reference(sym))
    with pytest.raises(GenerationError) as err:
        clause.addchild(Reference(sym))
    assert ("Item 'Reference' can't be child 1 of 'ACCAsyncQueueClause'"
            in str(err.value))
    # Check that the `queue` property now returns the expected value.
    assert clause.queue.symbol is sym


@pytest.mark.parametrize("cls, string", [(ACCCopyClause, "copy"),
                                         (ACCCopyInClause, "copyin"),
                                         (ACCCopyOutClause, "copyout"),
                                         (ACCCreateClause, "create"),
                                         (ACCDeleteClause, "delete")])
def test_acccopyclause(cls, string):
    '''
    Test the various ACCCopyXXXX clause nodes.
    '''
    clause = cls()
    assert clause._children_valid_format == "Reference"
    assert clause.clause_string == string
    # The only permitted child type is Reference.
    assert not clause._validate_child(
        0, Literal("1", ScalarType.integer_type()))
    assert clause._validate_child(
        0, Reference(DataSymbol("var", ScalarType.integer_type())))


@pytest.mark.parametrize("cls", [ACCCopyClause, ACCCopyInClause,
                                 ACCCopyOutClause, ACCCreateClause,
                                 ACCDeleteClause])
def test_acc_data_clause_reference_accesses(fortran_reader, cls):
    '''Test that the OpenACC data clauses record their direct references as
    INQUIRY accesses while index expressions remain data accesses.'''
    from psyclone.core import AccessType, Signature

    psyir = fortran_reader.psyir_from_source(
        "subroutine test()\n"
        "  type :: t\n"
        "    integer :: b(10)\n"
        "  end type\n"
        "  type(t) :: a(10)\n"
        "  integer :: i, j\n"
        "  do i = 1, 10\n"
        "    a(i)%b(j) = i\n"
        "  end do\n"
        "end subroutine\n")
    ref = None
    for candidate in psyir.walk(Reference):
        if (candidate.get_signature_and_indices()[0] ==
                Signature("a%b") and
                len(candidate.get_signature_and_indices()[1]) > 1):
            ref = candidate
            break
    assert ref is not None
    clause = cls(children=[ref.copy()])
    accesses = clause.reference_accesses()
    sig = Signature("a%b")
    assert sig in accesses
    assert all(info.access_type == AccessType.INQUIRY
               for info in accesses[sig])
    assert not accesses[sig].has_data_access()
    # Variables used in index expressions remain READ data accesses.
    for index_name in ("i", "j"):
        index_sig = Signature(index_name)
        assert index_sig in accesses
        assert accesses[index_sig].has_data_access()
        assert accesses[index_sig].is_read()
        assert not accesses[index_sig].is_written()
