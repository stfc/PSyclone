# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module implements PSyclone LFRic API by specialising the
    base class for managing the declaration and initialisation of a group of
    related entities within an Invoke or Kernel stub.'''

from __future__ import annotations

import abc
from typing import TYPE_CHECKING

from psyclone.errors import InternalError
from psyclone.psyGen import Kern
from psyclone.psyir.nodes import Assignment, Call
from psyclone.psyir.symbols import SymbolTable

if TYPE_CHECKING:
    from psyclone.domain.lfric.lfric_invoke import LFRicInvoke
    from psyclone.domain.lfric.lfric_kern import LFRicKern


class LFRicCollection:
    '''
    Base class for managing the declaration and initialisation of a
    group of related entities within an Invoke or Kernel stub

    :param node: the Kernel or Invoke for which to manage variable
                 declarations and initialisation.

    :raises InternalError: if the supplied node is not an LFRicInvoke or an
                           LFRicKern.

    '''
    def __init__(self, node: LFRicInvoke | LFRicKern):
        # Avoid circular dependencies
        # pylint: disable=import-outside-toplevel
        from psyclone.domain.lfric.lfric_invoke import LFRicInvoke
        from psyclone.domain.lfric.lfric_kern import LFRicKern

        if isinstance(node, LFRicInvoke):
            # We are handling declarations/initialisations for an Invoke
            self._invoke = node
            self._kernel = None
        elif isinstance(node, LFRicKern):
            # We are handling declarations for a Kernel stub
            self._invoke = None
            self._kernel = node
        else:
            raise InternalError(f"LFRicCollection takes only an LFRicInvoke "
                                f"or an LFRicKern but got: {type(node)}")

        # Whether or not the associated Invoke contains only Kernels that
        # operate on DoFs.
        if self._invoke:
            self._dofs_only = self._invoke.operates_on_dofs_only
        else:
            self._dofs_only = False

    @property
    def symtab(self) -> SymbolTable:
        '''
        :returns: associated symbol table.
        '''
        if self._invoke:
            return self._invoke.schedule.symbol_table
        # Otherwise it is a kernel
        return self._kernel._stub_symbol_table

    @property
    def kernel_calls(self) -> list[Kern]:
        '''
        :returns: associated kernels calls.

        '''
        if self._invoke:
            return self._invoke.schedule.kernels()
        # Otherwise it is a kernel
        return [self._kernel]

    @abc.abstractmethod
    def initialise(self, cursor: int) -> int:
        '''
        Add code to initialise the entities being managed by this class.
        We do nothing by default - it is up to the sub-class to override
        this method if initialisation is required.

        TODO #3737 - remove cursor argument.

        :param cursor: position where to add the next initialisation
            statements.

        :returns: Updated cursor value.

        '''

    def _get_cursor(self,
                    assigns: list[Assignment | Call],
                    cursor: int | None = None,
                    comment: str | None = None) -> int | None:
        '''
        Method to determine where in a Schedule to insert the initialisation
        statements required by this Collection.

        If a comment string is provided and matches with an existing
        Assignment then the position of the following statement is returned.
        Otherwise, if cursor is not None, it is returned unmodified.
        If cursor is None, the position following the last Assignment in
        the Schedule is returned.

        :param assigns: the existing Assignments in the Schedule.
        :param cursor: suggested cursor value (if any).
        :param comment: anchor comment to search for (if any).

        :returns: a suitable cursor (position in the InvokeSchedule) for
                  adding assignments.
        '''
        if not self._invoke:
            return cursor

        if comment:
            for assign in assigns:
                if assign.preceding_comment == comment:
                    return assign.position + 1

        if cursor is not None:
            return cursor

        # No cursor or comment supplied so find last assignment.
        if assigns:
            # Allow for case where last node is not immediate child
            # of schedule.
            indices = assigns[-1].path_from(self._invoke.schedule)
            return indices[0] + 1

        return 0

    @abc.abstractmethod
    def invoke_declarations(self) -> None:
        '''
        Add necessary Invoke declarations for this Collection.

        By default we just sanity check that the class is appropriately
        initialised - it is up to the sub-class to add required declarations.

        :raises InternalError: if the class has been instantiated for a
            kernel and not an invoke.

        '''
        if not self._invoke:
            raise InternalError(
                f"invoke_declarations() can only be called with an "
                f"{type(self).__name__} instantiated for an invoke (not a "
                f"kernel).")

    def stub_declarations(self) -> None:
        '''
        Add necessary Kernel Stub declarations for this Collection.

        By default we just sanity check that the class is appropriately
        initialised - it is up to the sub-class to add required declarations.

        :raises InternalError: if the class has been instantiated for an
            invoke and not a kernel.
        '''
        if not self._kernel:
            raise InternalError(
                f"stub_declarations() can only be called with an "
                f"{type(self).__name__} instantiated for a kernel (not an "
                f"invoke).")
