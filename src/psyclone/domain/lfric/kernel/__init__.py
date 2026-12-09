# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Module for Kernels in the LFRic domain.'''


from .columnwise_operator_arg_metadata import ColumnwiseOperatorArgMetadata
from .common_arg_metadata import CommonArgMetadata
from .common_declaration_metadata import CommonDeclarationMetadata
from .common_meta_arg_metadata import CommonMetaArgMetadata
from .common_metadata import CommonMetadata
from .evaluator_targets_metadata import EvaluatorTargetsMetadata
from .field_arg_metadata import FieldArgMetadata
from .field_vector_arg_metadata import FieldVectorArgMetadata
from .inter_grid_arg_metadata import InterGridArgMetadata
from .inter_grid_vector_arg_metadata import InterGridVectorArgMetadata
from .lfric_kernel_metadata import LFRicKernelMetadata
from .meta_args_metadata import MetaArgsMetadata
from .meta_funcs_arg_metadata import MetaFuncsArgMetadata
from .meta_funcs_metadata import MetaFuncsMetadata
from .meta_mesh_arg_metadata import MetaMeshArgMetadata
from .meta_mesh_metadata import MetaMeshMetadata
from .meta_ref_element_arg_metadata import MetaRefElementArgMetadata
from .meta_ref_element_metadata import MetaRefElementMetadata
from .operates_on_metadata import OperatesOnMetadata
from .operator_arg_metadata import OperatorArgMetadata
from .psyir import LFRicKernelContainer
from .scalar_arg_metadata import ScalarArgMetadata
from .scalar_array_arg_metadata import ScalarArrayArgMetadata
from .shapes_metadata import ShapesMetadata
