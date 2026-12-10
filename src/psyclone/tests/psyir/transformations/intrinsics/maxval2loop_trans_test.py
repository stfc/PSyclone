# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Module containing tests for the maxval2loop transformation.'''

import warnings

import pytest

from psyclone.psyir.nodes import Literal, Reference
from psyclone.psyir.symbols import DataSymbol, ScalarType
from psyclone.psyir.transformations import (
    Maxval2LoopTrans,
    TransformationError,
)
from psyclone.tests.utilities import Compile


def test_initialise():
    '''Test that we can create an instance of the transformation and that
    _INTRINSIC_NAME is set up as expected.

    '''
    trans = Maxval2LoopTrans()
    assert isinstance(trans, Maxval2LoopTrans)
    assert trans._INTRINSIC_NAME == "MAXVAL"


def test_loop_body():
    '''Test that the _loop_body method works as expected.'''
    trans = Maxval2LoopTrans()
    lhs = Reference(DataSymbol("i", ScalarType.real_type()))
    rhs = Literal("1.0", ScalarType.real_type())
    result = trans._loop_body(lhs, rhs)
    assert "MAX(i, 1.0)" in result.debug_string()


def test_init_var():
    '''Test that the _init_var method works as expected.'''
    trans = Maxval2LoopTrans()
    var_symbol = DataSymbol("var", ScalarType.real_type())
    result = trans._init_var(Reference(var_symbol))
    assert result.debug_string() == "-HUGE(var)"


def test_str():
    '''Test that the str method, implemented in the parent class, works
    as expected.

    '''
    trans = Maxval2LoopTrans()
    assert str(trans) == ("Convert the PSyIR MAXVAL intrinsic to equivalent "
                          "PSyIR code.")


def test_name():
    '''Test that the name method, implemented in the parent class, works
    as expected.

    '''
    trans = Maxval2LoopTrans()
    assert trans.name == "Maxval2LoopTrans"


def test_validate():
    '''Test that the validate method, implemented in the parent class,
    works as expected.

    '''
    trans = Maxval2LoopTrans()
    with pytest.raises(TransformationError) as info:
        trans.validate(None)
    assert ("Error in Maxval2LoopTrans transformation. The supplied node "
            "argument is not an intrinsic, found 'NoneType'."
            in str(info.value))


def test_apply(fortran_reader, fortran_writer, tmpdir):
    '''Test that the apply method, implemented in the parent class, works
    as expected.

    '''
    code = (
        "subroutine maxval_test(array,n,m)\n"
        "  integer :: n, m\n"
        "  real :: array(10,20)\n"
        "  real :: result\n"
        "  result = maxval(array)\n"
        "end subroutine\n")
    expected = (
        "subroutine maxval_test(array, n, m)\n"
        "  integer :: idx\n"
        "  integer :: idx_1\n"
        "  integer :: m\n"
        "  integer :: n\n"
        "  real :: reduction_var\n"
        "  real :: result\n"
        "  real, dimension(10,20) :: array\n\n"
        "  reduction_var = -HUGE(reduction_var)\n"
        "  do idx = 1, 20, 1\n"
        "    do idx_1 = 1, 10, 1\n"
        "      reduction_var = MAX(reduction_var, array(idx_1,idx))\n"
        "    enddo\n"
        "  enddo\n"
        "  result = reduction_var\n\n"
        "end subroutine maxval_test\n")
    psyir = fortran_reader.psyir_from_source(code)
    # FileContainer/Routine/Assignment/IntrinsicCall
    intrinsic_node = psyir.children[0].children[0].children[1]
    trans = Maxval2LoopTrans()
    trans.apply(intrinsic_node)
    result = fortran_writer(psyir)
    assert result == expected
    assert Compile(tmpdir).string_compiles(result)

    # TODO #2668 Remove this section of the test.
    # Test that we correctly see a deprecation warning from parent class
    # when passing an options dict.
    psyir = fortran_reader.psyir_from_source(code)
    # FileContainer/Routine/Assignment/IntrinsicCall
    intrinsic_node = psyir.children[0].children[0].children[1]
    with warnings.catch_warnings(record=True) as w:
        # Cause all warnings to be triggered.
        warnings.simplefilter("always")
        trans.apply(intrinsic_node, options={"test": "a"})
        assert len(w) == 1
        assert issubclass(w[0].category, DeprecationWarning)
        assert ("PSyclone Deprecation Warning: The 'options' parameter to "
                "Transformation.apply and Transformation.validate are now "
                "deprecated. Please use "
                "the individual arguments, or unpack the options with "
                "**options. See the Transformations section of the "
                "User guide for more details" in str(w[0].message))
