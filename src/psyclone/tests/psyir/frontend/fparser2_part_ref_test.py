# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Performs pytest tests on the parsing of Part_Ref in the fparser2
   PSyIR front-end.

'''
import pytest
from fparser.common.readfortran import FortranStringReader
from fparser.two.Fortran2003 import Execution_Part

from psyclone.errors import GenerationError
from psyclone.psyir.frontend.fparser2 import Fparser2Reader
from psyclone.psyir.nodes import ArrayReference, Call, KernelSchedule, Routine
from psyclone.psyir.symbols import (
    ArrayType,
    DataSymbol,
    RoutineSymbol,
    ScalarType,
    Symbol,
    UnresolvedType,
)


@pytest.mark.usefixtures("f2008_parser")
def test_handling_part_ref_with_symbol_type():
    '''Test that fparser2 Part_Ref is converted to an ArrayReference if
    the referenced symbol is DataSymbol kind.

    '''
    reader = FortranStringReader("x(2)=1")
    fparser2part_ref = Execution_Part.match(reader)[0][0]

    fake_parent = KernelSchedule.create('kernel')
    fake_parent.symbol_table.add(DataSymbol('x', ScalarType.integer_type()))

    processor = Fparser2Reader()
    processor.process_nodes(fake_parent, [fparser2part_ref])

    assert len(fake_parent.children) == 1
    assignment = fake_parent.children[0]
    assert len(assignment.children) == 2
    new_node = assignment.children[0]
    assert isinstance(new_node, ArrayReference)
    assert new_node.name == "x"
    assert len(new_node.children) == 1  # Array dimensions

    # Parse a complex array expression
    reader = FortranStringReader("x(i+3,j-4,(z*5)+1)=1")
    fparser2part_ref = Execution_Part.match(reader)[0][0]

    fake_parent = KernelSchedule.create('assign')
    array_type = ArrayType(ScalarType.integer_type(), [10, 10, 10])
    fake_parent.symbol_table.add(DataSymbol('x', array_type))
    fake_parent.symbol_table.add(DataSymbol('i', ScalarType.integer_type()))
    fake_parent.symbol_table.add(DataSymbol('j', ScalarType.integer_type()))
    fake_parent.symbol_table.add(DataSymbol('z', ScalarType.integer_type()))

    processor = Fparser2Reader()
    processor.process_nodes(fake_parent, [fparser2part_ref])
    # Check a new node was generated and connected to parent
    assert len(fake_parent.children) == 1
    new_node = fake_parent[0].lhs
    assert isinstance(new_node, ArrayReference)
    assert new_node.name == "x"
    assert len(new_node.children) == 3  # Array dimensions


def test_handling_part_ref_without_symbol_type(fortran_reader):
    '''Test that fparser2 Part_Ref is converted to a Call if the reference
    symbol is of unknown kind unless it is found on a specific location that
    we can infer it can only be an array (these rules are implemented in the
    _refine_symbols_with_usage_location method).

    '''
    code = (
        """
        module test_mod
           use other
        contains
          subroutine test
             ! On the lhs of the assignment is an array
             array1(i + unknown(i)) = 3 + 2 + unknown(i)

             ! If it has any triplet construct is an array
             tmp =  array2(i,i:j,j) + unknown(array3(:))

             ! If it is used as a part_ref and as a regular ref
             tmp = array4 * array4(3)

             ! Again used as a part_ref and as a regular ref
             tmp = array5(sum(array5))

             ! The previous is only true because functions must have
             ! parenthesis (in contrast to calls where they are optional)
             ! Make sure the one below is not miscategorised as an array
             tmp = notarray(sum(notarray()))
          end subroutine
        end module
    """)
    psyir = fortran_reader.psyir_from_source(code)
    st = psyir.children[0].children[0].symbol_table

    # 'unknown' and 'notarray' have not exactly match any rule, so we don't
    # know what type of symbol they are, and therefore are Calls to generic
    # Symbols
    # pylint: disable=unidiomatic-typecheck
    for name in ["unknown", "notarray"]:
        assert type(st.lookup(name)) is Symbol
        assert not any(ref.name.startswith(name)
                       for ref in psyir.walk(ArrayReference))
    assert all(call.symbol.name in ("unknown", "LBOUND", "UBOUND",
                                    "notarray", "SUM")
               for call in psyir.walk(Call))

    # 'array*' are DataSymbols of UnresolvedType, and therefore ArrayReference
    for name in ["array1", "array2", "array3", "array4", "array5"]:
        assert isinstance(st.lookup(name), DataSymbol)
        assert isinstance(st.lookup(name).datatype, UnresolvedType)
    assert all(ref.name.startswith("array")
               for ref in psyir.walk(ArrayReference))

    assert not isinstance(st.lookup("notarray"), DataSymbol)


def test_handling_part_ref_function(fortran_reader):
    '''Test that fparser2 Part_Ref is converted to the expected PSyIR
    tree structure when there is a function. The function will be a
    part_ref but will have a RoutineSymbol.

    '''
    code = (
        "module test_mod\n"
        "contains\n"
        "  subroutine test_sub()\n"
        "    integer :: a\n"
        "    integer :: i\n"
        "    a = test_func(i)\n"
        "  end subroutine\n"
        "  integer function test_func(i)\n"
        "    integer :: i\n"
        "    test_func = i\n"
        "  end function test_func\n"
        "end module\n")
    psyir = fortran_reader.psyir_from_source(code)

    function = psyir.children[0].children[1]
    assert function.name == "test_func"
    assert isinstance(function, Routine)
    assert isinstance(function.return_symbol, DataSymbol)
    assert isinstance(function.return_symbol.datatype, ScalarType)
    call = psyir.children[0].children[0].children[0].rhs
    assert isinstance(call, Call)
    assert call.routine.name == "test_func"
    symbol = call.scope.symbol_table.lookup("test_func")
    assert isinstance(symbol, RoutineSymbol)
    assert isinstance(symbol.datatype, ScalarType)
    assert symbol.datatype is function.return_symbol.datatype


def test_constructor_with_array_section(fortran_reader):
    """Reject a bare triplet in a constructor without retyping the type."""
    source = """
module kernel_mod
  type :: kernel_type
    type(arg_type) :: meta_args(1) = (/ arg_type(:, gh_real, gh_read) /)
  end type kernel_type
end module kernel_mod
"""
    with pytest.raises(GenerationError, match=(
        r"Expected a component value for argument 1 of derived-type "
        r"constructor 'arg_type' but found array section ':' in "
        r"'arg_type\(:, gh_real, gh_read\)'\."
    )):
        fortran_reader.psyir_from_source(source)
