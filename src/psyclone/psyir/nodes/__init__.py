# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2020-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' PSyIR nodes package module '''

# Preserve dependency order: sorting these imports causes circular imports.
# ruff: noqa: I001
from psyclone.psyir.nodes.array_constructor import ArrayConstructor
from psyclone.psyir.nodes.acc_clauses import (
    ACCAsyncQueueClause,
    ACCCopyClause,
    ACCCopyInClause,
    ACCCopyOutClause,
)
from psyclone.psyir.nodes.array_reference import ArrayReference
from psyclone.psyir.nodes.array_of_structures_reference import (
    ArrayOfStructuresReference,
)
from psyclone.psyir.nodes.assignment import Assignment
from psyclone.psyir.nodes.atomic_mixin import (
    AtomicDirectiveMixin,
    AtomicDirectiveType,
)
from psyclone.psyir.nodes.codeblock import (
    CodeBlock,
    Fparser2CodeBlock,
    TreeSitterCodeBlock,
)
from psyclone.psyir.nodes.container import Container
from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.scoping_node import ScopingNode
from psyclone.psyir.nodes.schedule import Schedule
from psyclone.psyir.nodes.return_stmt import Return
from psyclone.psyir.nodes.array_member import ArrayMember
from psyclone.psyir.nodes.array_of_structures_member import (
    ArrayOfStructuresMember,
)
from psyclone.psyir.nodes.operation import (
    BinaryOperation,
    Operation,
    UnaryOperation,
)
from psyclone.psyir.nodes.literal import Literal
from psyclone.psyir.nodes.complex_literal import ComplexLiteral
from psyclone.psyir.nodes.branching_node import BranchingNode
from psyclone.psyir.nodes.if_block import IfBlock
from psyclone.psyir.nodes.intrinsic_call import IntrinsicCall
from psyclone.psyir.nodes.reference import Reference
from psyclone.psyir.nodes.loop import Loop
from psyclone.psyir.nodes.extract_node import ExtractNode
from psyclone.psyir.nodes.kernel_schedule import KernelSchedule
from psyclone.psyir.nodes.member import Member
from psyclone.psyir.nodes.value_range_check_node import ValueRangeCheckNode
from psyclone.psyir.nodes.profile_node import ProfileNode
from psyclone.psyir.nodes.psy_data_node import PSyDataNode
from psyclone.psyir.nodes.read_only_verify_node import ReadOnlyVerifyNode
from psyclone.psyir.nodes.ranges import Range
from psyclone.psyir.nodes.routine import Routine
from psyclone.psyir.nodes.datanode import DataNode
from psyclone.psyir.nodes.statement import Statement
from psyclone.psyir.nodes.structure_reference import StructureReference
from psyclone.psyir.nodes.structure_member import StructureMember
from psyclone.psyir.nodes.call import Call, CallMatchingArgumentsNotFound
from psyclone.psyir.nodes.file_container import FileContainer
from psyclone.psyir.nodes.directive import (
    Directive,
    RegionDirective,
    StandaloneDirective,
)
from psyclone.psyir.nodes.dynamic_omp_task_directive import (
    DynamicOMPTaskDirective,
)
from psyclone.psyir.nodes.acc_directives import (
    ACCAtomicDirective,
    ACCDataDirective,
    ACCDirective,
    ACCEnterDataDirective,
    ACCKernelsDirective,
    ACCLoopDirective,
    ACCParallelDirective,
    ACCRegionDirective,
    ACCRoutineDirective,
    ACCStandaloneDirective,
    ACCUpdateDirective,
    ACCWaitDirective,
)
from psyclone.psyir.nodes.omp_directives import (
    OMPAtomicDirective,
    OMPBarrierDirective,
    OMPCriticalDirective,
    OMPDeclareTargetDirective,
    OMPDirective,
    OMPDoDirective,
    OMPLoopDirective,
    OMPMasterDirective,
    OMPParallelDirective,
    OMPParallelDoDirective,
    OMPRegionDirective,
    OMPSerialDirective,
    OMPSimdDirective,
    OMPSingleDirective,
    OMPStandaloneDirective,
    OMPTargetDirective,
    OMPTaskloopDirective,
    OMPTaskwaitDirective,
    OMPTeamsDistributeParallelDoDirective,
    OMPTeamsLoopDirective,
)
from psyclone.psyir.nodes.unknown_directive import UnknownDirective
from psyclone.psyir.nodes.clause import Clause, OperatorClause
from psyclone.psyir.nodes.omp_clauses import (
    OMPDefaultClause,
    OMPDependClause,
    OMPFirstprivateClause,
    OMPGrainsizeClause,
    OMPNogroupClause,
    OMPNowaitClause,
    OMPNumTasksClause,
    OMPPrivateClause,
    OMPReductionClause,
    OMPScheduleClause,
    OMPSharedClause,
)
from psyclone.psyir.nodes.omp_task_directive import OMPTaskDirective
from psyclone.psyir.nodes.while_loop import WhileLoop
from psyclone.psyir.nodes.select_type import SelectType
from psyclone.psyir.nodes.type_guard import TypeGuard

# The entities in the __all__ list are made available to import directly from
# this package e.g. 'from psyclone.psyir.nodes import Literal'
__all__ = [
        'ArrayConstructor',
        'ArrayMember',
        'ArrayReference',
        'ArrayOfStructuresMember',
        'ArrayOfStructuresReference',
        'Assignment',
        'AtomicDirectiveType',
        'AtomicDirectiveMixin',
        'BinaryOperation',
        'Call',
        'CallMatchingArgumentsNotFound',
        'Clause',
        'ComplexLiteral',
        'Container',
        'DataNode',
        'FileContainer',
        'IfBlock',
        'IntrinsicCall',
        'Literal',
        'Loop',
        'Member',
        'Node',
        'OperatorClause',
        'Operation',
        'Range',
        'Reference',
        'Return',
        'Routine',
        'Schedule',
        'Statement',
        'StructureMember',
        'StructureReference',
        'UnaryOperation',
        'ScopingNode',
        'WhileLoop',
        # PSyclone-specific nodes
        'KernelSchedule',
        # PSyData Nodes
        'PSyDataNode',
        'ExtractNode',
        'ProfileNode',
        'ReadOnlyVerifyNode',
        'ValueRangeCheckNode',
        # Directive Nodes
        'Directive',
        'RegionDirective',
        'StandaloneDirective',
        # OpenACC Directive Nodes
        'ACCAtomicDirective',
        'ACCDirective',
        'ACCRegionDirective',
        'ACCStandaloneDirective',
        'ACCDataDirective',
        'ACCEnterDataDirective',
        'ACCParallelDirective',
        'ACCLoopDirective',
        'ACCKernelsDirective',
        'ACCUpdateDirective',
        'ACCRoutineDirective',
        # OpenACC Clause Nodes
        'ACCCopyClause',
        'ACCCopyInClause',
        'ACCCopyOutClause',
        # OpenMP Directive Nodes
        'OMPAtomicDirective',
        'OMPBarrierDirective',
        'OMPDirective',
        'OMPRegionDirective',
        'OMPStandaloneDirective',
        'OMPParallelDirective',
        'OMPSerialDirective',
        'OMPSingleDirective',
        'OMPMasterDirective',
        'OMPTaskloopDirective',
        'OMPTaskDirective',
        'DynamicOMPTaskDirective',
        'OMPDoDirective',
        'OMPParallelDoDirective',
        'OMPTaskwaitDirective',
        'OMPTargetDirective',
        'OMPLoopDirective',
        'OMPDeclareTargetDirective',
        'OMPSimdDirective',
        'OMPTeamsDistributeParallelDoDirective',
        'OMPTeamsLoopDirective',
        'UnknownDirective',
        'OMPCriticalDirective',
        # OMP Clause Nodes
        'OMPGrainsizeClause',
        'OMPNogroupClause',
        'OMPNowaitClause',
        'OMPNumTasksClause',
        'OMPPrivateClause',
        'OMPDefaultClause',
        'OMPReductionClause',
        'OMPScheduleClause',
        'OMPFirstprivateClause',
        'OMPSharedClause',
        'OMPDependClause',
        'SelectType',
        'BranchingNode',
        'TypeGuard'
        ]
