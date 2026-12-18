# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Tests for the deprecated KernelModuleInlineTrans wrapper."""

import warnings

from psyclone.domain.common.transformations import KernelModuleInlineTrans
from psyclone.psyir.transformations import CopyRoutineToLocalContainerTrans


def test_kernel_module_inline_trans_deprecated_wrapper():
    """Construction warns and returns a usable replacement transformation."""
    with warnings.catch_warnings(record=True) as caught:
        warnings.simplefilter("always")
        trans = KernelModuleInlineTrans()

    assert len(caught) == 1
    assert caught[0].category is DeprecationWarning
    assert str(caught[0].message) == (
        "KernelModuleInlineTrans is deprecated; "
        "use CopyRoutineToLocalContainerTrans instead.")
    assert isinstance(trans, CopyRoutineToLocalContainerTrans)
