# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module provides the LFRicLoopBounds Class that handles all variables
    required for specifying loop limits within an LFRic PSy-layer routine.'''

from psyclone.domain.lfric import LFRicCollection, LFRicLoop, LFRicTypes
from psyclone.psyir.nodes import Assignment, Call, Literal, Reference
from psyclone.psyir.symbols import DataSymbol


class LFRicLoopBounds(LFRicCollection):
    '''
    Handles all variables required for specifying loop limits within
    an LFRic PSy-layer routine.
    '''

    def initialise(self, _=None) -> int:
        '''
        Updates the PSyIR so that all of the variables holding the lower
        and upper bounds of all loops in an Invoke are initialised.

        :returns: Updated cursor value.

        :raises InternalError: if no Kernels exist in the invoke schedule.

        '''
        assigns_calls = self._invoke.schedule.walk((Assignment, Call))
        assign_map: dict[DataSymbol, Assignment] = {}
        for node in assigns_calls:
            if not isinstance(node, Assignment):
                continue
            assign_map[node.lhs.symbol] = node

        # Loop bounds go just before the first kernel and after any existing
        # assignments or calls (cheap way of ensuring dependencies satisfied).
        cursor = self._get_cursor(assigns_calls)

        loops = self._invoke.schedule.walk(LFRicLoop)
        first = True
        for idx, loop in enumerate(loops):

            if loop.loop_type == "null":
                # Generic or 'null' loops don't need any variables to be set
                continue

            if (isinstance(loop.start_expr, Reference) and
                    loop.start_expr.symbol in assign_map):
                continue

            # Set the lower bound
            bound_psyir = loop.lower_bound_psyir()
            if isinstance(bound_psyir, Literal):
                loop.start_expr = bound_psyir
            else:
                root_name = f"loop{idx}_start"
                lbound = self.symtab.new_symbol(
                    root_name, symbol_type=DataSymbol,
                    datatype=LFRicTypes("LFRicIntegerScalarDataType")())
                assignment = Assignment.create(
                        lhs=Reference(lbound),
                        rhs=bound_psyir)
                loop.start_expr = Reference(lbound)
                self._invoke.schedule.addchild(assignment, cursor)

                cursor += 1
                if first:
                    assignment.preceding_comment = (
                        "Set-up all of the loop bounds")
                    first = False

            # Set the upper bound
            if loop.loop_type not in ("cells_in_colour", "tiles_in_colour",
                                      "cells_in_tile"):
                bnd_psyir = loop.upper_bound_psyir()
                if (isinstance(bnd_psyir, Reference) and
                        bnd_psyir.symbol.is_scalar):
                    # Upper bound is a scalar expression so use it in place.
                    loop.stop_expr = bnd_psyir
                else:
                    # Otherwise create a new symbol and assign it the result
                    # of the expression.
                    root_name = f"loop{idx}_stop"
                    ubound = self.symtab.new_symbol(
                        root_name, symbol_type=DataSymbol,
                        datatype=LFRicTypes("LFRicIntegerScalarDataType")())
                    assign = Assignment.create(
                        lhs=Reference(ubound),
                        rhs=loop.upper_bound_psyir())
                    self._invoke.schedule.addchild(assign, cursor)
                    if first:
                        assign.preceding_comment = (
                            "Set-up all of the loop bounds")
                        first = False

                    cursor += 1
                    # The upper bound is then a reference to the new Symbol.
                    loop.stop_expr = Reference(ubound)
            else:
                # If it needs a colour look-up, it has to be in-place
                loop.stop_expr = loop.upper_bound_psyir()

        return cursor
