# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Transformation module, containing all generic (API independent)
transformations and base classes.
'''

# Order of TransformationError is not alphabetical because otherwise it
# produces an ImportError due to cyclic dependencies
# ruff: noqa: I001
from .transformation_error import TransformationError
from .acc_kernels_trans import ACCKernelsTrans
from .acc_update_trans import ACCUpdateTrans
from .allarrayaccess2loop_trans import AllArrayAccess2LoopTrans
from .arrayaccess2loop_trans import ArrayAccess2LoopTrans
from .arrayassignment2loops_trans import ArrayAssignment2LoopsTrans
from .copy_routine_to_local_container_trans import (
    CopyRoutineToLocalContainerTrans,
)
from .debug_checksum_trans import DebugChecksumTrans
from .chunk_loop_trans import ChunkLoopTrans
from .extract_trans import ExtractTrans
from .fold_conditional_return_expressions_trans import (
    FoldConditionalReturnExpressionsTrans,
)
from .hoist_local_arrays_trans import HoistLocalArraysTrans
from .hoist_loop_bound_expr_trans import HoistLoopBoundExprTrans
from .hoist_trans import HoistTrans
from .increase_rank_loop_arrays_trans import IncreaseRankLoopArraysTrans
from .inline_trans import InlineTrans
from .intrinsics.abs2code_trans import Abs2CodeTrans
from .intrinsics.dotproduct2code_trans import DotProduct2CodeTrans
from .intrinsics.matmul2code_trans import Matmul2CodeTrans
from .intrinsics.max2code_trans import Max2CodeTrans
from .intrinsics.maxval2loop_trans import Maxval2LoopTrans
from .intrinsics.min2code_trans import Min2CodeTrans
from .intrinsics.minval2loop_trans import Minval2LoopTrans
from .intrinsics.sign2code_trans import Sign2CodeTrans
from .intrinsics.sum2loop_trans import Sum2LoopTrans
from .loop_fuse_trans import LoopFuseTrans
from .loop_swap_trans import LoopSwapTrans
from .loop_tiling_trans import LoopTilingTrans
from .loop_trans import LoopTrans
from .value_range_check_trans import ValueRangeCheckTrans
from .maximal_region_trans import MaximalRegionTrans
from .omp_critical_trans import OMPCriticalTrans
from .omp_loop_trans import OMPLoopTrans
from .omp_minimise_sync_trans import OMPMinimiseSyncTrans
from .omp_target_trans import OMPTargetTrans
from .omp_taskwait_trans import OMPTaskwaitTrans
from .omp_task_trans import OMPTaskTrans
from .parallel_loop_trans import ParallelLoopTrans
from .intrinsics.product2loop_trans import Product2LoopTrans
from .profile_trans import ProfileTrans
from .psy_data_trans import PSyDataTrans
from .read_only_verify_trans import ReadOnlyVerifyTrans
from .region_trans import RegionTrans
from .replace_induction_variables_trans import ReplaceInductionVariablesTrans
from .replace_reference_by_literal_trans import ReplaceReferenceByLiteralTrans
from .reference2arrayrange_trans import Reference2ArrayRangeTrans
from .scalarisation_trans import ScalarisationTrans
from .parallel_region_trans import ParallelRegionTrans
from .omp_taskloop_trans import OMPTaskloopTrans
from .omp_declare_target_trans import OMPDeclareTargetTrans
from .acc_loop_trans import ACCLoopTrans
from .omp_parallel_loop_trans import OMPParallelLoopTrans
from .maximal_omp_parallel_region_trans import MaximalOMPParallelRegionTrans
from .omp_parallel_trans import OMPParallelTrans
from .datanode_to_temp_trans import DataNodeToTempTrans
from .move_trans import MoveTrans

# Metatransformations
from .metatransformations.arrayintrinsic2loop_trans import (
    ArrayIntrinsic2LoopTrans,
)
from .metatransformations.intrinsic2code_trans import Intrinsic2CodeTrans
from .metatransformations.omp_cpu_routine_trans import OMPCPURoutineTrans

# For AutoAPI documentation generation
__all__ = [
    "ACCKernelsTrans",
    "ACCUpdateTrans",
    "AllArrayAccess2LoopTrans",
    "ArrayAccess2LoopTrans",
    "ArrayAssignment2LoopsTrans",
    "DebugChecksumTrans",
    "ChunkLoopTrans",
    "CopyRoutineToLocalContainerTrans",
    "ExtractTrans",
    "FoldConditionalReturnExpressionsTrans",
    "HoistLocalArraysTrans",
    "HoistLoopBoundExprTrans",
    "HoistTrans",
    "IncreaseRankLoopArraysTrans",
    "InlineTrans",
    "Abs2CodeTrans",
    "DotProduct2CodeTrans",
    "Matmul2CodeTrans",
    "Max2CodeTrans",
    "Min2CodeTrans",
    "Sign2CodeTrans",
    "Sum2LoopTrans",
    "LoopFuseTrans",
    "LoopSwapTrans",
    "LoopTilingTrans",
    "LoopTrans",
    "Maxval2LoopTrans",
    "Minval2LoopTrans",
    "OMPCPURoutineTrans"
    "OMPLoopTrans",
    "OMPMinimiseSyncTrans",
    "OMPTargetTrans",
    "OMPTaskTrans",
    "OMPTaskwaitTrans",
    "ParallelLoopTrans",
    "Product2LoopTrans",
    "ProfileTrans",
    "PSyDataTrans",
    "ReadOnlyVerifyTrans",
    "Reference2ArrayRangeTrans",
    "RegionTrans",
    "ReplaceInductionVariablesTrans",
    "ReplaceReferenceByLiteralTrans",
    "TransformationError",
    "ValueRangeCheckTrans",
    "ParallelRegionTrans",
    "OMPTaskloopTrans",
    "OMPDeclareTargetTrans",
    "ACCLoopTrans",
    "OMPParallelLoopTrans",
    "MaximalRegionTrans",
    "OMPCriticalTrans",
    "MaximalOMPParallelRegionTrans",
    "OMPParallelTrans",
]
