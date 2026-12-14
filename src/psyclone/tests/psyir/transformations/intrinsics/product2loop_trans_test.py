# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Module containing tests for the product2loop transformation.'''

import pytest

from psyclone.psyir.nodes import Literal, Reference
from psyclone.psyir.symbols import DataSymbol, ScalarType
from psyclone.psyir.transformations import (
    Product2LoopTrans,
    TransformationError,
)
from psyclone.tests.utilities import Compile


def test_initialise():
    '''Test that we can create an instance of the transformation and that
    _INTRINSIC_NAME is set up as expected.

    '''
    trans = Product2LoopTrans()
    assert isinstance(trans, Product2LoopTrans)
    assert trans._INTRINSIC_NAME == "PRODUCT"


def test_loop_body():
    '''Test that the _loop_body method works as expected.'''
    trans = Product2LoopTrans()
    lhs = Reference(DataSymbol("i", ScalarType.real_type()))
    rhs = Literal("1.0", ScalarType.real_type())
    result = trans._loop_body(lhs, rhs)
    assert "i * 1.0" in result.debug_string()


@pytest.mark.parametrize("name,precision,one", [
    (ScalarType.Intrinsic.REAL, ScalarType.Precision.UNDEFINED, "1.0"),
    (ScalarType.Intrinsic.INTEGER, ScalarType.Precision.UNDEFINED, "1"),
    (ScalarType.Intrinsic.REAL,
     Reference(DataSymbol("r_def", ScalarType.integer_type())),
     "1.0_r_def")])
def test_init_var(name, precision, one):
    '''Test that the _init_var method works as expected. Test with real,
    integer and with a specified precision.

    '''
    trans = Product2LoopTrans()
    datatype = ScalarType(name, precision)
    var_symbol = DataSymbol("var", datatype)
    result = trans._init_var(var_symbol)
    assert result.debug_string() == one


def test_str():
    '''Test that the str method, implemented in the parent class, works
    as expected.

    '''
    trans = Product2LoopTrans()
    assert str(trans) == ("Convert the PSyIR PRODUCT intrinsic to equivalent "
                          "PSyIR code.")


def test_name():
    '''Test that the name method, implemented in the parent class, works
    as expected.

    '''
    trans = Product2LoopTrans()
    assert trans.name == "Product2LoopTrans"


def test_validate():
    '''Test that the validate method, implemented in the parent class,
    works as expected.

    '''
    trans = Product2LoopTrans()
    with pytest.raises(TransformationError) as info:
        trans.validate(None)
    assert ("Error in Product2LoopTrans transformation. The supplied node "
            "argument is not an intrinsic, found 'NoneType'."
            in str(info.value))


def test_apply(fortran_reader, fortran_writer, tmpdir):
    '''Test that the apply method, implemented in the parent class, works
    as expected.

    '''
    code = (
        "subroutine product_test(array,n,m)\n"
        "  integer :: n, m\n"
        "  real :: array(10,20)\n"
        "  real :: result\n"
        "  result = product(array)\n"
        "end subroutine\n")
    expected = (
        "  reduction_var = 1.0\n"
        "  do idx = 1, 20, 1\n"
        "    do idx_1 = 1, 10, 1\n"
        "      reduction_var = reduction_var * array(idx_1,idx)\n"
        "    enddo\n"
        "  enddo\n"
        "  result = reduction_var\n")
    psyir = fortran_reader.psyir_from_source(code)
    # FileContainer/Routine/Assignment/IntrinsicCall
    intrinsic_node = psyir.children[0].children[0].children[1]
    trans = Product2LoopTrans()
    trans.apply(intrinsic_node)
    result = fortran_writer(psyir)
    assert expected in result
    assert Compile(tmpdir).string_compiles(result)
