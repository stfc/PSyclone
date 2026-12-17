# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module contains the transformations for GOcean.
'''

from .gocean_alg_invoke_2_psy_call_trans import GOceanAlgInvoke2PSyCallTrans
from .gocean_const_loop_bounds_trans import GOConstLoopBoundsTrans
from .gocean_extract_trans import GOceanExtractTrans
from .gocean_loop_fuse_trans import GOceanLoopFuseTrans
from .gocean_move_iteration_boundaries_inside_kernel_trans import (
    GOMoveIterationBoundariesInsideKernelTrans,
)
from .gocean_omp_loop_trans import GOceanOMPLoopTrans
from .gocean_omp_parallel_loop_trans import GOceanOMPParallelLoopTrans
from .gocean_opencl_trans import GOOpenCLTrans
from .raise_psyir_2_gocean_kern_trans import RaisePSyIR2GOceanKernTrans
