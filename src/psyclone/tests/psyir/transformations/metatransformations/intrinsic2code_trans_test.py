# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module contains the tests for the Intrinsic2CodeTrans
metatransformation.'''

import logging

import pytest

from psyclone.psyir.nodes import IntrinsicCall
from psyclone.psyir.transformations import (
    Abs2CodeTrans,
    DotProduct2CodeTrans,
    Intrinsic2CodeTrans,
    Matmul2CodeTrans,
    Max2CodeTrans,
    Maxval2LoopTrans,
    Min2CodeTrans,
    Minval2LoopTrans,
    Product2LoopTrans,
    Sign2CodeTrans,
    Sum2LoopTrans,
)

LOGGER_NAME = ("psyclone.psyir.transformations.metatransformations."
               "intrinsic2code_trans")


def test_intrinsic2code_trans_validate(fortran_reader):
    '''
    Tests the validate method of the Intrinsic2CodeTrans
    metatransformation.
    '''
    with pytest.raises(TypeError) as err:
        Intrinsic2CodeTrans().validate(123)
    assert ("Input node to Intrinsic2CodeTrans must be an IntrinsicCall "
            "but received 'int'." in str(err.value))


@pytest.mark.parametrize("code, transformation", [
    ("j = MAXVAL(i)", Maxval2LoopTrans),
    ("j = MINVAL(i)", Minval2LoopTrans),
    ("j = PRODUCT(i)", Product2LoopTrans),
    ("j = SUM(i)", Sum2LoopTrans),
    ("j = DOT_PRODUCT(i, i)", DotProduct2CodeTrans),
    ("j = ABS(i)", Abs2CodeTrans),
    ("j = MAX(i(0), i(1))", Max2CodeTrans),
    ("j = MIN(i(0), i(1))", Min2CodeTrans),
    ("j = SIGN(i(0), +0.5)", Sign2CodeTrans),
    ("j = MATMUL(i, i)", Matmul2CodeTrans),
    ])
def test_intrinsic2code_trans_apply(fortran_reader, monkeypatch,
                                    code, transformation):
    '''Test the apply function of the Intrinsic2CodeTrans
    metatransformation calls the apply method of the correct
    subtransformation.
    '''
    code = f"""subroutine test
  integer, dimension(:) :: i
  integer :: j

  {code}

  end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)

    def error_func(self, *args, **kwargs):
        '''
        Monkeypatched apply function for the used transformation.
        '''
        raise TypeError("Test function usage.")
    monkeypatch.setattr(transformation, "apply", error_func)
    intrinsic = psyir.walk(IntrinsicCall)[0]
    with pytest.raises(TypeError) as err:
        Intrinsic2CodeTrans().apply(intrinsic)
    assert ("Test function usage." in str(err.value))


def test_intrinsic2code_trans_apply_logging(fortran_reader, caplog):
    '''Test the apply function of the Intrinsic2CodeTrans metatransformation
    logs a message when an unsupported Intrinsic is found.'''
    code = """subroutine test
    real :: j

    j = log10(j)
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    intrinsic = psyir.walk(IntrinsicCall)[0]
    with caplog.at_level(logging.DEBUG, logger=LOGGER_NAME):
        Intrinsic2CodeTrans().apply(intrinsic)
    assert ("Input node was intrinsic of type 'LOG10' which is not "
            "transformed by Intrinsic2CodeTrans. Supported intrinsics are "
            in caplog.text)
