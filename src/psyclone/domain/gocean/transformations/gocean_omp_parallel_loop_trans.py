# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''GOcean-specific OpenMP parallel loop transformation.'''

from typing import Any

from psyclone.psyir.nodes import Loop
from psyclone.psyir.transformations import OMPParallelLoopTrans
from psyclone.psyir.transformations.transformation_error import (
    TransformationError,
)
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class GOceanOMPParallelLoopTrans(OMPParallelLoopTrans):
    '''GOcean-specific OpenMP Do loop transformation.

    Adds GOcean-specific validity checks that the supplied loop is an
    inner or outer loop. The base class performs the transformation.

    :param omp_directive: the OpenMP loop directive to use. Defaults to
        "do".
    :param omp_schedule: the OpenMP schedule to use. Must be one of
        'runtime', 'static', 'dynamic', 'guided' or 'auto'. Defaults to
        'static'.

    '''

    def __init__(self, omp_directive: str = "do",
                 omp_schedule: str = "static") -> None:
        super().__init__(omp_directive=omp_directive,
                         omp_schedule=omp_schedule)

    def __str__(self) -> str:
        return "Add an OpenMP Parallel Do directive to a GOcean loop"

    def apply(self, node: Loop, options: dict[str, Any] | None = None,
              **kwargs: Any) -> None:
        '''Perform GOcean-specific loop checks and apply the transformation.

        :param node: a Loop node from an AST.
        :param options: a dictionary with transformation options.

        :raises TransformationError: if the supplied node is not an inner or
            outer loop.

        '''
        self.validate(node, options=options, **kwargs)
        if node.loop_type not in ["inner", "outer"]:
            raise TransformationError(
                f"Error in {self.name} transformation.  The requested loop"
                " is not of type inner or outer.")
        super().apply(node, options=options, **kwargs)


__all__ = ["GOceanOMPParallelLoopTrans"]
