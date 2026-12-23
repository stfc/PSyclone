# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2018-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''PSyclone transformation script for LFRic to apply GPU offloading directives.
Also adds redundant computation to the level-1 halo for setval_* generically.

'''
import os
import sys

from psyclone.domain.common.transformations import KernelInlineTrans
from psyclone.domain.lfric import LFRicConstants
from psyclone.domain.lfric.lfric_builtins import LFRicBuiltIn
from psyclone.domain.lfric.transformations import (
    LFRicLoopFuseTrans,
    LFRicRedundantComputationTrans,
)
from psyclone.psyir.nodes import (
    Call,
    Directive,
    FileContainer,
    IntrinsicCall,
    Loop,
    Routine,
    Schedule,
)
from psyclone.psyir.transformations import (
    ACCKernelsTrans,
    ACCLoopTrans,
    CopyRoutineToLocalContainerTrans,
    Matmul2CodeTrans,
    OMPDeclareTargetTrans,
    OMPParallelTrans,
    OMPTargetTrans,
    TransformationError,
)
from psyclone.transformations import (
    ACCParallelTrans,
    ACCRoutineTrans,
    LFRicColourTrans,
    LFRicOMPLoopTrans,
    OMPLoopTrans,
)

# Names of any invoke that we won't add any GPU offloading
INVOKE_EXCLUSIONS = [
    # Uses globals arrays not annotated with "declare target"
    "invoke_6_nudging_ecmwf_vert_interp_kernel_type",
    # Module inlining creates a name exceeding the Fortran identifier limit.
    "invoke_6_blpert_increment_kernel_type",
    # GPU validation cannot resolve aerosol_optical_depth.
    "invoke_3_sw_kernel_type",
    "invoke_6_lw_kernel_type",
    # nvfortran cannot use pgf90_template_i8 on the device.
    "invoke_16_eliminated_theta_q2t_kernel_type",
]

# nvfortran fails to compile target regions in these PSy-layer files.
FILE_EXCLUSIONS = [
    "conv_gr_alg_mod_psy",
    "radiation_alg_mod_psy",
]

# We won't attempt to inline calls to routines or kernels with these names
# because they're not computationally important or cause runtime errors.
INLINE_EXCLUSIONS = [
    "abort", "logging",
    # TODO #3611: The problem could be the L/UBOUND offloaded intrinsics.
    "sample_eos_operators_code_inlined_",
    "apply_mixed_wp_operator_code_inlined_",
    "compute_geopotential_code_inlined_",
]

OFFLOAD_DIRECTIVES = os.getenv('LFRIC_OFFLOAD_DIRECTIVES', "none")

RESOLVE_IMPORTS = ['constants_mod']


def _replace_matmuls(sched: Schedule):
    '''
    Attempts to replace all MATMUL intrinsic calls with inline
    code.

    :param sched: schedule to transform.

    '''
    matrans = Matmul2CodeTrans()

    for call in sched.walk(Call):
        call: Call
        # The NVIDIA compiler (as at 25.3) will sometimes fail to compile
        # code with calls to MATMUL with a claim that they are not
        # available on the device, e.g.:
        # Call to NVHPC runtime function not supported -
        #   pgf90_matmul_real4_i8
        # Therefore, if we are unable to replace a MATMUL by generic code,
        # the resulting TransformationError will signal (to the calling
        # routine) that we are not to mark this kernel for offload.
        if (isinstance(call, IntrinsicCall) and
                call.intrinsic == IntrinsicCall.Intrinsic.MATMUL):
            try:
                matrans.apply(call)
            except TransformationError as err:
                print(f"Matmul2Code failed with: {err}")


def trans(psyir: FileContainer) -> None:
    '''Applies PSyclone colouring and GPU offloading transformations. Any
    kernels that cannot be offloaded to GPU are parallelised using OpenMP
    on the CPU.

    :param psyir: the PSyIR of the PSy-layer.

    '''
    fusetrans = LFRicLoopFuseTrans()
    rtrans = LFRicRedundantComputationTrans()
    ctrans = LFRicColourTrans()
    otrans = LFRicOMPLoopTrans()
    const = LFRicConstants()
    cpu_parallel = OMPParallelTrans()
    mod_inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans = KernelInlineTrans()

    if OFFLOAD_DIRECTIVES.startswith("omp"):
        # Use OpenMP offloading
        loop_offloading_trans = OMPLoopTrans(
            omp_directive="teamsdistributeparalleldo",
            omp_schedule="none"
        )
        # OpenMP does not have a kernels parallelism directive equivalent
        # to OpenACC 'kernels'
        kernels_trans = None
        gpu_region_trans = OMPTargetTrans()
        gpu_annotation_trans = OMPDeclareTargetTrans()
    elif OFFLOAD_DIRECTIVES.startswith("acc"):
        # Use OpenACC offloading
        loop_offloading_trans = ACCLoopTrans()
        kernels_trans = ACCKernelsTrans()
        gpu_region_trans = ACCParallelTrans(default_present=False)
        gpu_annotation_trans = ACCRoutineTrans()
    else:
        print(f"The PSyclone transformation script expects the "
              f"LFRIC_OFFLOAD_DIRECTIVES to be set to 'omp', 'omp_uniform', "
              f"'acc' or 'acc_uniform' but found '{OFFLOAD_DIRECTIVES}'.")
        sys.exit(-1)

    print(f"PSy name = '{psyir.name}'")

    for subroutine in psyir.walk(Routine):

        print(f"Transforming invoke '{subroutine.name}' ...")

        # Make setval_c compute redundantly to the level 1 halo if it
        # is in its own loop and only if it has an iteration space that is
        # *not* restricted to owned dofs.
        for loop in subroutine.loops():
            if loop.iteration_space == "dof":
                if len(loop.kernels()) == 1:
                    if loop.kernels()[0].name in ["setval_c"]:
                        rtrans.apply(loop, options={"depth": 1})

        if (subroutine.name.lower() in INVOKE_EXCLUSIONS or
                psyir.name.lower() in FILE_EXCLUSIONS):
            print(f"Not adding GPU offloading to invoke '{subroutine.name}'")
            offload = False
        else:
            offload = True

        # Keep a record of any kernels we fail to offload.
        failed_inline = set()
        failed_to_offload = set()

        # Colour loops over cells unless they are on discontinuous spaces
        # (alternatively we could annotate the kernels with atomics)
        for loop in subroutine.loops():
            if loop.iteration_space.endswith("cell_column"):
                if (loop.field_space.orig_name not in
                        const.VALID_DISCONTINUOUS_NAMES):
                    ctrans.apply(loop)

        # We need to Module-inline all Kernels inside the loops and then mark
        # them with GPU-enabling directive or Inline them.
        for loop in subroutine.loops():
            for kern in loop.kernels():
                if not offload or isinstance(kern, LFRicBuiltIn):
                    # BuiltIns and kernels inside excluded invokes do
                    # not need inlining/annotations.
                    continue

                # Attempt to module-inline the kernel.
                try:
                    mod_inline_trans.apply(kern)
                    print(f"Module-inline successful for kernel "
                          f"'{kern.name}'")
                except TransformationError as err:
                    failed_inline.add(kern.name.lower())
                    print(f"Module-inline failed for kernel "
                          f"'{kern.name}' due to:\n{err.value}")

                # Ensure MATMULs within the kernel are also inlined
                for routine in kern.get_callees():
                    _replace_matmuls(routine)

                try:
                    # Attempt annotations first, since if inlining fails
                    # during lowering we can't fallback at that point
                    gpu_annotation_trans.apply(kern)
                    print(f"Annotation successful for kernel "
                          f"'{kern.name}'")
                    try:
                        if kern.name in INLINE_EXCLUSIONS:
                            continue
                        if OFFLOAD_DIRECTIVES.startswith("acc"):
                            # TODO #423: PSyclone doesn't support the OpenACC
                            # private clause yet, which we need for the inlined
                            # version
                            continue
                        # For the kernels that can be on the GPU, attempt to
                        # fully inline them to improve performance.
                        inline_trans.apply(kern)
                        print(f"Kernel '{kern.name}' marked for deferred "
                              f"inlining")
                    except TransformationError:
                        # If it fails continue as normal, as the kernel will
                        # still be on the GPU (just not inlined)
                        continue
                except TransformationError as err:
                    failed_to_offload.add(kern.name.lower())
                    print(f"Annotation failed for kernel '{kern.name}' "
                          f"due to:\n{err.value}")

        # Try to fuse all of the loops.
        loops = subroutine.loops()
        num_loops = len(loops)
        current_index = 0
        # Keep trying to fuse loops wherever possible
        while current_index < num_loops-1:
            try:
                fusetrans.apply((loops[current_index],
                                 loops[current_index+1]))
                kernel_names = [k.name.lower() for k in
                                loops[current_index].kernels()]
                # If fusion is successful then we have 1 fewer remaining
                # loop and continue at the same index to keep trying to
                # fuse.
                num_loops = num_loops - 1
                print(f"Fusion successful: {kernel_names}, "
                      f"{psyir.name}:{subroutine.name}")
            except TransformationError:
                # If fusion fails we move to the next loop.
                current_index = current_index + 1
        # Add GPU offloading to loops
        for loop in subroutine.walk(Loop):
            kernel_names = [k.name.lower() for k in loop.kernels()]
            if offload and all(name not in failed_to_offload for name in
                               kernel_names):
                try:
                    if loop.loop_type == "colours":
                        pass
                    if loop.loop_type == "cells_in_colour":
                        loop_offloading_trans.apply(
                            loop, options={"independent": True})
                        gpu_region_trans.apply(loop.ancestor(Directive))
                        print(f"Offload with cell colouring: {kernel_names}")
                    if loop.loop_type == "":
                        loop_offloading_trans.apply(
                            loop, options={"independent": True})
                        gpu_region_trans.apply(loop.ancestor(Directive))
                        print(f"Offload independent loop: {kernel_names}")
                    if loop.loop_type == "dof":
                        # Loops over dofs can contain reductions
                        if kernels_trans:
                            # If kernel offloading is available it should
                            # manage them
                            kernels_trans.apply(loop)
                        else:
                            # Otherwise, if the reductions exist, they will
                            # be detected by the dependencyAnalysis and raise
                            # a TransformationError captured below
                            loop_offloading_trans.apply(
                                loop, options={"independent": True})
                            gpu_region_trans.apply(loop.ancestor(Directive))
                        print(f"Offload with dof loop: {kernel_names}")
                        # Alternatively we could use loop parallelism with
                        # reduction clauses
                except TransformationError as err:
                    print(f"Failed to offload loop with {kernel_names} "
                          f"because: {err}")

        # Apply OpenMP thread parallelism for any kernels we've not been able
        # to offload to GPU.
        for loop in subroutine.walk(Loop):
            if not offload or any(kern.name.lower() in failed_to_offload for
                                  kern in loop.kernels()):
                if loop.loop_type not in ["colours", "null"]:
                    cpu_parallel.apply(loop)
                    otrans.apply(loop, options={"reprod": True})
                    kernel_names = [kn.name for kn in loop.kernels()]
                    print(f"Added OMP threading to loop with {kernel_names}")
