# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module provides the KernelModuleInlineTrans transformation which is
now just a backwards-compatability wrapper around the PSyIR
CopyRoutineToLocalContainerTrans transformation.'''

import warnings

from psyclone.psyir.transformations import CopyRoutineToLocalContainerTrans


class KernelModuleInlineTrans(CopyRoutineToLocalContainerTrans):
    '''This class has been deprecated.
       Use CopyRoutineToLocalContainerTrans instead.'''
    def __new__(cls, *args, **kwargs):
        warnings.warn(
            "KernelModuleInlineTrans is deprecated; "
            "use CopyRoutineToLocalContainerTrans instead.",
            DeprecationWarning,
            stacklevel=2,
        )
        return super().__new__(cls)
