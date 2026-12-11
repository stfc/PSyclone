# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module contains pytest tests for the LFRicLoopBounds collection
class. '''

import os

import pytest

from psyclone.domain.lfric import LFRicInvokeSchedule, LFRicLoopBounds
from psyclone.errors import InternalError
from psyclone.parse.algorithm import parse
from psyclone.psyGen import PSyFactory
from psyclone.psyir import symbols
from psyclone.tests.lfric_build import LFRicBuild
from psyclone.tests.utilities import get_invoke

BASE_PATH = os.path.join(
    os.path.dirname(os.path.dirname(os.path.dirname(
        os.path.abspath(__file__)))), "test_files", "lfric")
TEST_API = "lfric"


def test_lbounds_construction():
    ''' Check that we can create an LFRicLoopBounds object. '''
    # We need a valid LFRicInvoke node and the easiest way to get one of
    # those is to create one from code.
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.0.1_single_named_invoke.f90"),
                           api=TEST_API)
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)
    invoke = psy.invokes.invoke_list[0]
    lbounds = LFRicLoopBounds(invoke)
    assert isinstance(lbounds, LFRicLoopBounds)


def test_lbounds_initialise(monkeypatch, fortran_writer):
    ''' Test the initialise method of LFRicLoopBounds. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.0.1_single_named_invoke.f90"),
                           api=TEST_API)
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)
    invoke = psy.invokes.invoke_list[0]

    table = invoke.schedule.symbol_table
    invoke.setup_psy_layer_symbols()
    lbounds = LFRicLoopBounds(invoke)
    lbounds.initialise(0)

    # Check that new symbols exist
    stop_sym = table.lookup("loop0_stop")
    assert stop_sym.datatype.intrinsic == symbols.ScalarType.Intrinsic.INTEGER

    assert "Set-up all of the loop bounds" in fortran_writer(invoke.schedule)
    # Monkeypatch the schedule so that it appears to have no loops.
    monkeypatch.setattr(invoke.schedule, "loops", lambda: [])
    lbounds = LFRicLoopBounds(invoke)
    # The initialise() should not raise an error but nothing should be
    # added to the PSyIR tree.
    lbounds.initialise(0)
    # Symbols representing loop bounds should be unaffected.
    assert table.lookup("loop0_stop") is stop_sym

    # If there are no kernels then we should get an error.
    invoke.schedule = LFRicInvokeSchedule(symbols.RoutineSymbol("test"))
    lbounds = LFRicLoopBounds(invoke)
    with pytest.raises(InternalError,
                       match="Cannot initialise loop bounds until Kernels"):
        lbounds.initialise(0)


def test_lower_bound_expression(tmp_path):
    '''
    Test a case where the loop lower bound is not simply unity. Use a
    kernel that operates only in the halo region.

    '''
    psy, invoke = get_invoke("1.4.1_into_halos_plus_domain_invoke.f90",
                             TEST_API, dist_mem=True, idx=0)
    code = str(psy.gen).lower()

    assert ("    loop0_start = mesh%get_last_edge_cell() + 1\n"
            "    loop0_stop = mesh%get_last_halo_cell(hdepth)\n"
            "    do cell = loop0_start, loop0_stop, 1" in code)

    # Check that a repeated call to loop initialisation does not change
    # anything.
    invoke.loop_bounds.initialise(0)
    new_code = str(psy.gen).lower()

    assert ("    loop0_start = mesh%get_last_edge_cell() + 1\n"
            "    loop0_stop = mesh%get_last_halo_cell(hdepth)\n"
            "    do cell = loop0_start, loop0_stop, 1" in new_code)

    assert LFRicBuild(tmp_path).code_compiles(psy)
