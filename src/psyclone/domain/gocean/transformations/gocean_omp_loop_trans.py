# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''GOcean-specific orphan OpenMP loop transformation.'''

from typing import Any

from psyclone.psyir.nodes import Loop
from psyclone.psyir.transformations import OMPLoopTrans, TransformationError
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class GOceanOMPLoopTrans(OMPLoopTrans):
    '''GOcean-specific orphan OpenMP loop transformation.

    Adds GOcean-specific validity checks that the node is an inner or outer
    loop.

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
        return "Add the selected OpenMP loop directive to a GOcean loop"

    def validate(self, node: Loop,
                 options: dict[str, Any] | None = None,
                 **kwargs: Any) -> None:
        '''Check that the supplied loop is a valid target for parallelisation.

        :param node: the candidate loop for parallelising using OMP Do.
        :param options: a dictionary with transformation options.

        :raises TransformationError: if the loop type is not "inner" or
            "outer".

        '''
        super().validate(node, options=options, **kwargs)
        if node.loop_type not in ["inner", "outer"]:
            raise TransformationError(
                f"Error in {self.name} transformation. The requested loop is"
                " not of type inner or outer.")

    def apply(self, node: Loop, options: dict[str, Any] | None = None,
              **kwargs: Any) -> None:
        '''Apply this transformation to a GOcean loop.

        :param node: the loop to transform.
        :param options: a dictionary with transformation options.

        '''
        super().apply(node, options=options, **kwargs)


__all__ = ["GOceanOMPLoopTrans"]
