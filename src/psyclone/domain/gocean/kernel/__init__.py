# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Module to capture GOcean-specific PSyIR for the Kernel
layer.

'''

from psyclone.domain.gocean.kernel.metadata import (
    GOceanArgumentMetadata,
    GOceanFieldArgMetadata,
    GOceanGridPropertyArgMetadata,
    GOceanKernelMetadata,
    GOceanPointwiseMetadata,
    GOceanScalarArgMetadata,
    GOceanStencilMetadata,
)
from psyclone.domain.gocean.kernel.gocean_kernel_container import (
    GOceanKernelContainer)

__all__ = [
    "GOceanKernelContainer",
    "GOceanArgumentMetadata",
    "GOceanFieldArgMetadata",
    "GOceanGridPropertyArgMetadata",
    "GOceanKernelMetadata",
    "GOceanPointwiseMetadata",
    "GOceanScalarArgMetadata",
    "GOceanStencilMetadata",
]
