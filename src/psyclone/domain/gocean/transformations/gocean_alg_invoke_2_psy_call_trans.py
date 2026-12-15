# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2023-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Transform a PSyclone GOcean algorithm-layer-specific invoke call
into a call to the corresponding PSy-layer routine.

'''
from typing import Any

from psyclone.domain.common.algorithm import AlgorithmInvokeCall
from psyclone.domain.common.transformations import AlgInvoke2PSyCallTrans
from psyclone.psyir.nodes import Node
from psyclone.utils import transformation_documentation_wrapper


@transformation_documentation_wrapper
class GOceanAlgInvoke2PSyCallTrans(AlgInvoke2PSyCallTrans):
    '''Transforms a GOceanAlgorithmInvokeCall into a standard Call to a
    generated PSy-layer routine.

    This transformation would normally be written as a lowering method
    on a GOceanAlgorithmInvokeCall. However, we don't always want to
    lower the code as we want the flexibility to also be able to
    output algorithm-layer code containing invoke's. We therefore need
    to selectively apply the lowering, which is naturally written as a
    transformation.

    '''
    def apply(self, node: AlgorithmInvokeCall,
              **kwargs: Any) -> None:
        '''Apply the transformation to the supplied algorithm invoke call.

        :param node: a GOcean algorithm invoke call.

        '''
        super().apply(node, **kwargs)

    def get_arguments(self, node: AlgorithmInvokeCall,
                      **kwargs: Any) -> list[Node]:
        '''Creates the GOcean processed (lowered) argument list from the
        argument lists of the kernels within the invoke call.

        :param node: a GOcean algorithm invoke call.
        :param kwargs: additional transformation options.

        :returns: the processed (lowered) argument list.

        '''
        arguments = []
        for kern in node.arguments:
            for arg in kern.children:
                self._add_arg(arg, arguments)
        return arguments
