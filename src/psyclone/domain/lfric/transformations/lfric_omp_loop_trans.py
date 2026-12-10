# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module provides the LFRic-specific OpenMP loop transformation.'''

from typing import Any

from psyclone.configuration import Config
from psyclone.psyir.nodes import Loop
from psyclone.psyir.transformations.omp_loop_trans import OMPLoopTrans
from psyclone.psyir.transformations.transformation_error import (
    TransformationError,
)
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class LFRicOMPLoopTrans(OMPLoopTrans):

    ''' LFRic specific orphan OpenMP loop transformation. Adds
    LFRic-specific validity checks.

    :param str omp_schedule: the OpenMP schedule to use. Must be one of \
        'runtime', 'static', 'dynamic', 'guided' or 'auto'. Defaults to \
        'static'.

    '''
    def __init__(self, omp_schedule="static"):
        super().__init__(omp_directive="do", omp_schedule=omp_schedule)

    def __str__(self):
        return "Add an OpenMP DO directive to an LFRic loop"

    def validate(self, node, options=None, **kwargs):
        ''' Perform LFRic specific loop validity checks for the
        OMPLoopTrans.

        :param node: the Node in the Schedule to check
        :type node: :py:class:`psyclone.psyir.nodes.Node`
        :param options: a dictionary with options for transformations
                        and validation.
        :type options: Optional[Dict[str, Any]]

        :raises TransformationError: if an OMP loop transform would create
            incorrect code.

        '''
        # Since this function potentially modifies the user's option
        # dictionary, create a copy:
        options = options.copy() if options else {}

        # Make sure the default is set:
        options["reprod"] = options.get("reprod",
                                        Config.get().reproducible_reductions)

        # This transformation allows to parallelise loops with potential
        # dependencies because we use cell colouring to guarantee that
        # neighbours are not updated at the same time.
        options["force"] = True
        super().validate(node, options=options)

        # If the loop is not already coloured then check whether or not
        # it should be
        if (node.loop_type not in ('cells_in_colour', 'tiles_in_colour',
                                   'cells_in_tile')
                and node.has_inc_arg()):
            raise TransformationError(
                f"Error in {self.name} transformation. The kernel has an "
                f"argument with INC access. Colouring is required.")

    def apply(self, node: Loop, options: dict[str, Any] | None = None,
              **kwargs: Any) -> None:
        ''' Apply LFRic specific OMPLoopTrans.

        :param node: the Node in the Schedule to check.
        :param options: a dictionary with options for transformations
                        and validation.

        '''
        # TODO #2668: Deprecate options dict. Since this Transformation
        # overrides the input options we will need to do the same with
        # the input **kwargs, preferable with a warning or logging message
        # explaining that the input is overridden (unless the behaviour of
        # this Transformation is updated.

        # Since this function potentially modifies the user's option
        # dictionary, create a copy:
        options = options.copy() if options else {}
        # Make sure the default is set:
        options["reprod"] = options.get("reprod",
                                        Config.get().reproducible_reductions)

        # This transformation allows to parallelise loops with potential
        # dependencies because we use cell colouring to guarantee that
        # neighbours are not updated at the same time.
        options["force"] = True

        super().apply(node, options)


__all__ = ["LFRicOMPLoopTrans"]
