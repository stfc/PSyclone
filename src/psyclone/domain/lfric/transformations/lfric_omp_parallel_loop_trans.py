# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module provides the LFRic-specific OpenMP parallel loop transformation.'''

from typing import Any

from psyclone.configuration import Config
from psyclone.domain.lfric.lfric_constants import LFRicConstants
from psyclone.domain.lfric.lfric_loop import LFRicLoop
from psyclone.domain.lfric.transformations.lfric_omp_loop_trans import (
    LFRicOMPLoopTrans,
)
from psyclone.psyGen import Kern
from psyclone.psyir.transformations.omp_parallel_loop_trans import (
    OMPParallelLoopTrans,
)
from psyclone.psyir.transformations.omp_parallel_trans import OMPParallelTrans
from psyclone.psyir.transformations.transformation_error import (
    TransformationError,
)
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper(add_subtransformations=False)
class LFRicOMPParallelLoopTrans(OMPParallelLoopTrans):

    ''' LFRic-specific OpenMP loop transformation. Adds LFRic specific
        validity checks. Actual transformation is done by the
        :py:class:`base class <OMPParallelLoopTrans>`.

        :param str omp_directive: choose which OpenMP loop directive to use.
            Defaults to "do".
        :param str omp_schedule: the OpenMP schedule to use. Must be one of
            'runtime', 'static', 'dynamic', 'guided' or 'auto'. Defaults to
            'static'.

    '''

    _SUB_TRANSFORMATIONS = [LFRicOMPLoopTrans, OMPParallelTrans]

    def __init__(self, omp_directive="do", omp_schedule="static"):
        super().__init__(omp_directive=omp_directive,
                         omp_schedule=omp_schedule)

    def __str__(self):
        return "Add an OpenMP Parallel Do directive to an LFRic loop"

    def validate(self, node: LFRicLoop, options=None, **kwargs):
        '''
        Perform LFRic-specific loop validity checks then call the `validate`
        method of the base class.

        :param node: the Node in the Schedule to check
        :param options: a dictionary with options for transformations.
        :type options: Optional[Dict[str, Any]]

        :raises TransformationError: if the supplied Node is not an LFRicLoop.
        :raises TransformationError: if the associated loop requires
            colouring.
        '''
        if not isinstance(node, LFRicLoop):
            raise TransformationError(
                f"Error in {self.name} transformation. The supplied node "
                f"must be an LFRicLoop but got '{type(node).__name__}'")

        # If the loop is not already coloured then check whether or not
        # it should be. If the field space is discontinuous (including
        # any_discontinuous_space) then we don't need to worry about
        # colouring.
        const = LFRicConstants()
        if node.field_space.orig_name not in const.VALID_DISCONTINUOUS_NAMES:
            if (node.loop_type not in ('cells_in_colour', 'tiles_in_colour')
                    and node.has_inc_arg()):
                raise TransformationError(
                    f"Error in {self.name} transformation. The kernel has an "
                    f"argument with INC access but the loop is of type "
                    f"'{node.loop_type}'. Colouring is required.")
        # As this is a domain-specific loop, we don't perform general
        # dependence analysis because it is too conservative and doesn't
        # account for the special steps taken for such a loop at code-
        # generation time (e.g. the way we ensure variables are given the
        # correct sharing attributes).
        local_options = options.copy() if options else {}
        local_options["force"] = True
        super().validate(node, options=local_options, **kwargs)

    def apply(self, node: LFRicLoop,
              options: dict[str, Any] | None = None,
              **kwargs: Any) -> None:
        '''
        Applies the LFRicOMPParallelLoopTrans to the supplied Loop.

        If reproducible reductions are enabled, and the specified
        omp_directive is 'do' then this will instead apply
        LFRicOMPLoopTrans and LFricOMPParallelTrans to the input
        node instead.

        :param node: the Node in the Schedule to transform.
        :param options: a dictionary with options for transformations.
        '''
        if (Config.get().reproducible_reductions
                and self.omp_directive == "do"):
            kerns = node.walk(Kern)
            if any([kern.is_reduction for kern in kerns]):
                # TODO #2668: LFRicOMPLoopTrans doesn't yet use keyword
                # arguments, so we don't pull them out with split_kwargs.
                # TODO #3257: Is the option behaviour consistent?
                _, _, par_kwargs = self.split_kwargs(**kwargs)
                ltrans = LFRicOMPLoopTrans(omp_schedule=self.omp_schedule)
                ltrans.apply(node, options=options)
                ptrans = OMPParallelTrans()
                ptrans.apply(node.parent.parent, options=options,
                             **par_kwargs)
                return
        super().apply(node, options=options, **kwargs)


__all__ = ["LFRicOMPParallelLoopTrans"]
