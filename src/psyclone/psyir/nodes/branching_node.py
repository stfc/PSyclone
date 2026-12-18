# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Common interface for statements selecting mutually exclusive branches."""

from abc import ABC, abstractmethod

from psyclone.psyir.nodes.datanode import DataNode
from psyclone.psyir.nodes.node import Node
from psyclone.psyir.nodes.schedule import Schedule
from psyclone.psyir.nodes.statement import Statement


class BranchingNode(Statement, ABC):
    """A statement executing at most one of its alternative schedules.

    Branches are returned in source order. ``discriminant`` is the expression
    evaluated to choose a branch (including inquiry-only selectors such as
    :py:class:`~psyclone.psyir.nodes.SelectType` selectors). An absent default
    permits execution of no branch.
    """

    @property
    @abstractmethod
    def branches(self) -> tuple[Schedule, ...]:
        """:returns: the mutually exclusive branch bodies in source order."""

    @property
    @abstractmethod
    def discriminant(self) -> DataNode:
        """:returns: the expression evaluated to choose a branch."""

    @property
    @abstractmethod
    def is_exhaustive(self) -> bool:
        """:returns: whether a branch is guaranteed to be selected."""

    def next_accesses(self) -> list[Node]:
        """
        :returns: the nodes containing next accesses of all the symbols
            accessed within this node. For each symbol this includes every
            possible control flow until a guaranteed write is found.
        """
        access_nodes = [child for branch in self.branches for child in branch]
        next_accesses = self._get_next_accesses(access_nodes)
        # Find all the next_accesses for value-accessing References in the
        # discriminant (skipping inquiry-only references).
        # Avoid circular imports.
        # pylint: disable=import-outside-toplevel
        from psyclone.psyir.nodes.reference import Reference
        from psyclone.psyir.tools import DefinitionUseChain
        refs = [
            ref
            for ref in self.discriminant.walk(Reference)
            if ref.is_read or ref.is_write
        ]
        if refs:
            chain = DefinitionUseChain(refs)
            var_accesses = chain.find_forward_accesses()
            self._merge_accesses_dict(next_accesses, var_accesses)

        return next_accesses

    def previous_accesses(self) -> list[Node]:
        """
        :returns: the nodes containing previous accesses of all the symbols
            accessed within this node. For each symbol this includes every
            possible control flow until a guaranteed write is found.
        """
        access_nodes = [child for branch in self.branches for child in branch]
        prev_accesses = self._get_prev_accesses(access_nodes)
        # Find all the previous_accesses for value-accessing References in the
        # discriminant (skipping inquiry-only references).
        # Avoid circular imports.
        # pylint: disable=import-outside-toplevel
        from psyclone.psyir.nodes.reference import Reference
        from psyclone.psyir.tools import DefinitionUseChain
        refs = [
            ref
            for ref in self.discriminant.walk(Reference)
            if ref.is_read or ref.is_write
        ]
        if refs:
            chain = DefinitionUseChain(refs)
            var_accesses = chain.find_backward_accesses()
            self._merge_accesses_dict(prev_accesses, var_accesses)

        return prev_accesses
