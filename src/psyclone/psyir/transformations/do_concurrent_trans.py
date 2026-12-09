# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Transformation to mark a Loop as concurrent. '''

from typing import Any

from psyclone.psyir.nodes import Loop
from psyclone.psyir.transformations.parallel_loop_trans import (
    ParallelLoopTrans,
)
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper(inherit=False)
class DoConcurrentTrans(ParallelLoopTrans):
    '''
    FIXME
    '''

    def _directive(self) -> None:
        return None

    def apply(self, node: Loop, collapse: bool | int = True,
              **kwargs: dict[str, Any]) -> None:
        '''
        TODO
        '''
        self.validate(node, **kwargs)
        collapsible_loops = 0
        if collapse is not False:
            collapsible_loops = self._get_collapsible_loops(
                    node, collapse=collapse
            )
        if collapsible_loops > 0:
            node.is_concurrent = collapsible_loops
        else:
            node.is_concurrent = True
