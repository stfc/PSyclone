# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2025-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

# Imports and placeholders are completed as part of the exercise.
# ruff: noqa: F401, F841

'''Python script intended to be passed to PSyclone via the -s option.
It adds OpenMP offload directives to all kernels.
'''

from copy_kernels_and_fuse_loops import trans as fuse_trans

from psyclone.domain.common.transformations import KernelModuleInlineTrans
from psyclone.gocean1p0 import GOKern
from psyclone.psyir.nodes import Directive, FileContainer, Loop, Routine
from psyclone.psyir.transformations import OMPTargetTrans, TransformationError
from psyclone.transformations import OMPDeclareTargetTrans, OMPLoopTrans


def trans(psyir: FileContainer) -> None:
    '''
    Take the supplied psyir object, apply kernel inlining and loop fusion,
    then add OpenMP offloading directives.

    :param psyir: the PSyIR layer to transform.

    '''

    declare_target = OMPDeclareTargetTrans()

    # Use existing fuse script to fuse all loops
    fuse_trans(psyir)

    # Module inline all kernels (so they can be modified)
    # Then add an OpenMP routine statement to each of them:
    module_inline = KernelModuleInlineTrans()
    for kern in psyir.walk(GOKern):
        module_inline.apply(kern)
        # TODO3: Add the declare target.
        ...

    loop_offloading = OMPLoopTrans(
        # TODO1: Create the teamsdistributeparalleldo transformation.
        ...
    )
    target_trans = OMPTargetTrans()

    for subroutine in psyir.walk(Routine):
        # TODO2: Either use walk, then you need to check for
        #  outer loops, or you loop over children of the schedule,
        #  but then you need to check that each child is indeed a loop
        for loop in subroutine.walk(Loop):
            # TODO2: Check loop.loop_type, or if the child
            # is a loop, then apply loop_offloading.
            ...

            # TODO3: Now you also need to add target_trans around the
            # directive. The ``ancestor`` method is the easiest
            # option (look for the first node of type ``Directive``).
            # Using ``parent`` works, but be aware that there is a
            # ``Schedule`` node, so you would need ``parent.parent``.
            target_trans.apply(...)
