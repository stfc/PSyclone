# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Tool module, containing all generic (API independent) tools.
'''

from psyclone.psyir.tools.array_index_analysis import (ArrayIndexAnalysis,
    ArrayIndexAnalysisOptions)
from psyclone.psyir.tools.call_tree_utils import CallTreeUtils
from psyclone.psyir.tools.definition_use_chains import DefinitionUseChain
from psyclone.psyir.tools.dependency_tools import DTCode, DependencyTools
from psyclone.psyir.tools.fortran_to_z3 import FortranToZ3
from psyclone.psyir.tools.read_write_info import ReadWriteInfo
from psyclone.psyir.tools.reduction_inference import ReductionInferenceTool
from psyclone.psyir.tools.scalar_assignment_tracker import (
    ScalarAssignmentTracker, ScalarKind, ScalarVersionFactory)

# For AutoAPI documentation generation.
__all__ = ['ArrayIndexAnalysis',
           'ArrayIndexAnalysisOptions',
           'CallTreeUtils',
           'DTCode',
           'DefinitionUseChain',
           'DependencyTools',
           'FortranToZ3',
           'ReadWriteInfo',
           'ReductionInferenceTool',
           'ScalarAssignmentTracker',
           'ScalarKind',
           'ScalarVersionFactory']
