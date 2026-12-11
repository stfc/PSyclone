# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Common interface for statements selecting mutually exclusive branches."""

from abc import ABC, abstractmethod

from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.schedule import Schedule
from psyclone.psyir.nodes.statement import Statement


class BranchingNode(Statement, ABC):
    """A statement executing at most one of its alternative schedules.

    Branches are returned in source order. Selection expressions describe
    value accesses evaluated before entering a branch; inquiry-only selectors
    need not be included. An absent default permits execution of no branch.
    """

    @property
    @abstractmethod
    def branches(self) -> tuple[Schedule, ...]:
        """:returns: the mutually exclusive branch bodies in source order."""

    @property
    @abstractmethod
    def selection_expressions(self) -> tuple[Node, ...]:
        """:returns: value expressions evaluated to select a branch."""

    @property
    @abstractmethod
    def is_exhaustive(self) -> bool:
        """:returns: whether a branch is guaranteed to be selected."""
