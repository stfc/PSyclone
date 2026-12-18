# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module tests the LFRicInvoke class using pytest. '''

import pytest

from psyclone.configuration import Config
from psyclone.domain.lfric import FunctionSpace, LFRicConstants, LFRicInvoke
from psyclone.domain.lfric.lfric_global_reductions import (
    LFRicGlobalMax,
    LFRicGlobalSum,
)
from psyclone.errors import GenerationError, InternalError
from psyclone.psyGen import Kern
from psyclone.psyir.nodes import Loop
from psyclone.psyir.transformations import OMPParallelTrans
from psyclone.tests.lfric_build import LFRicBuild
from psyclone.tests.utilities import get_invoke
from psyclone.transformations import LFRicOMPLoopTrans

TEST_API = "lfric"


def test_lfricinvoke_first_access():
    ''' Tests that we raise an error if LFRicInvoke.first_access(name) is
    called for an argument name that doesn't exist '''
    _, invoke = get_invoke("1.7_single_invoke_3scalar.f90",
                           api=TEST_API, dist_mem=True, idx=0)
    with pytest.raises(GenerationError) as excinfo:
        invoke.first_access("not_an_arg")
    assert ("Failed to find any kernel argument with name"
            in str(excinfo.value))


def test_lfricinvoke_arg_for_fs():
    ''' Test that LFRicInvoke.arg_for_funcspace() raises an error if
    passed an invalid or unused function space.

    '''
    _, invoke = get_invoke("1_single_invoke.f90", api=TEST_API, idx=0,
                           dist_mem=True)
    with pytest.raises(InternalError) as err:
        _ = invoke.arg_for_funcspace(FunctionSpace("waah", "waah"))
    const = LFRicConstants()
    assert (f"Unrecognised function space 'waah'. The supported spaces are "
            f"{const.VALID_FUNCTION_SPACE_NAMES}" in str(err.value))
    with pytest.raises(GenerationError) as excinfo:
        invoke.arg_for_funcspace(FunctionSpace("wtheta", None))
    assert "No argument found on 'wtheta' space" in str(excinfo.value)


def test_lfricinvoke_uniq_declns_intent_inv_argtype():
    ''' Tests that we raise an error when LFRicInvoke.unique_declns_by_intent()
    is called with at least one invalid argument type. '''
    _, invoke = get_invoke("1.7_single_invoke_3scalar.f90",
                           api=TEST_API, dist_mem=True, idx=0)
    with pytest.raises(InternalError) as excinfo:
        invoke.unique_declns_by_intent(["gh_invalid"])
    const = LFRicConstants()
    assert (f"Invoke.unique_declns_by_intent() called with at least one "
            f"invalid argument type. Expected one of "
            f"{const.VALID_ARG_TYPE_NAMES} but found ['gh_invalid']."
            in str(excinfo.value))


def test_lfricinvoke_uniq_declns_intent_invalid_intrinsic():
    ''' Tests that we raise an error when Invoke.unique_declns_by_intent()
    is called for an invalid intrinsic type. '''
    _, invoke = get_invoke("1.7_single_invoke_3scalar.f90", idx=0,
                           api=TEST_API, dist_mem=True)
    with pytest.raises(InternalError) as excinfo:
        invoke.unique_declns_by_intent(["gh_scalar"], intrinsic_type="triple")
    const = LFRicConstants()
    assert (f"Invoke.unique_declns_by_intent() called with an invalid "
            f"intrinsic argument data type. Expected one of "
            f"{const.VALID_INTRINSIC_TYPES} but found 'triple'."
            in str(excinfo.value))


def test_lfricinvoke_uniq_declns_intent_ops(tmp_path):
    ''' Tests that LFRicInvoke.unique_declns_by_intent() returns the correct
    list of arguments for operator arguments. '''
    psy, invoke = get_invoke("4.4_multikernel_invokes.f90", idx=0,
                             api=TEST_API, dist_mem=True)
    args = invoke.unique_declns_by_intent(["gh_operator"])
    assert args['inout'] == []
    args_out = [arg.declaration_name for arg in args['out']]
    assert args_out == ['op']
    assert args['in'] == []

    assert LFRicBuild(tmp_path).code_compiles(psy)


def test_lfricinvoke_uniq_declns_intent_cma_ops(tmp_path):
    ''' Tests that LFRicInvoke.unique_declns_by_intent() returns the correct
    list of arguments for columnwise operator arguments. '''
    psy, invoke = get_invoke("20.5_multi_cma_invoke.f90", idx=0,
                             api=TEST_API, dist_mem=True)
    args = invoke.unique_declns_by_intent(["gh_columnwise_operator"])
    args_out = [arg.declaration_name for arg in args['out']]
    assert args_out == ['cma_op1']
    args_inout = [arg.declaration_name for arg in args['inout']]
    assert args_inout == ['cma_opc']
    args_in = [arg.declaration_name for arg in args['in']]
    assert args_in == ['cma_opb']

    assert LFRicBuild(tmp_path).code_compiles(psy)


def test_lfricinvoke_global_reductions():
    '''
    Check the construction of an LFRicInvoke containing a GlobalSum.
    '''
    _, invoke = get_invoke("15.9.2_X_innerproduct_X_builtin.f90", idx=0,
                           api=TEST_API, dist_mem=True)
    assert isinstance(invoke.schedule[1], LFRicGlobalSum)
    _, invoke = get_invoke("15.10.9_min_max_X_builtin.f90", idx=0,
                           api=TEST_API, dist_mem=True)
    assert isinstance(invoke.schedule[4], LFRicGlobalMax)


def test_lfricinvoke_setup_psy_layer_symbols(monkeypatch, dist_mem):
    '''
    Tests for the setup_psy_layer_symbols() method.
    '''
    config = Config.get()
    monkeypatch.setattr(config, "_reproducible_reductions", True)
    _, invoke = get_invoke("15.9.2_X_innerproduct_X_builtin.f90", idx=0,
                           api=TEST_API, dist_mem=dist_mem)
    schedule = invoke.schedule
    otrans = LFRicOMPLoopTrans()
    rtrans = OMPParallelTrans()
    # Apply an OpenMP do to the loop
    for child in schedule.children:
        if isinstance(child, Loop):
            otrans.apply(child, {"reprod": True})
    # Apply an OpenMP Parallel for all loops
    rtrans.apply(schedule.children[0:2])
    # Check that setup_psy_layer_symbols() populates the symbol table.
    assert "f1_proxy" in invoke.schedule.symbol_table
    invoke.setup_psy_layer_symbols()
    assert invoke.schedule.symbol_table.lookup_with_tag("omp_num_threads")
    assert "omp_get_max_threads" in invoke.schedule.symbol_table


def test_lfricinvoke_invalid_reduction(monkeypatch):
    '''
    Check that the LFRicInvoke constructor raises the expected error if it
    encounters an unknown type of reduction.

    '''
    # This is not easy to trigger so we resort to monkeypatching the definition
    # of one of the kernels to give it an invalid reduction type.
    from psyclone.domain.lfric.lfric_builtins import LFRicMaxvalXKern
    monkeypatch.setattr(LFRicMaxvalXKern, "_reduction_type", "wrong")

    with pytest.raises(InternalError) as err:
        _ = get_invoke("15.10.9_min_max_X_builtin.f90", idx=0,
                       api=TEST_API, dist_mem=True)
    assert ("Unrecognised reduction 'wrong' found for kernel 'maxval_x'"
            in str(err.value))


def test_lfricinvoke_halo_depths():
    '''
    Test that the construction of an LFRicInvoke sets up the symbols
    holding the various halo depths.
    '''
    _, invoke = get_invoke("1.4_into_halos_invoke.f90", idx=0,
                           api=TEST_API, dist_mem=True)
    assert invoke._alg_unique_halo_depth_args == ["hdepth"]


@pytest.mark.parametrize(
    "test_file, kern_idx, arg_spaces",
    # 2nd kernel has args on ADS, AS and Any W2
    [("4.13_multikernel_invokes_w3_anyd.f90", 1,
     [(0, "any_discontinuous_space_1", "any_discontinuous_space_1"),
      # Any-space has been resolved to W0
      (1, "any_space_1", "w0"),
      # Any-W2 is left unchanged (since we know it's W2 and continuous)
      (2, "any_w2", "any_w2")]),
     ("4.17_multikernel_invokes_cell_dof_builtin.f90", 3,
      [(1, "any_space_1", "w1"),
       (2, "any_space_1", "w1")])])
def test_invoke_resolve_spaces(monkeypatch, test_file, kern_idx, arg_spaces):
    '''
    Test the _resolve_function_spaces() method.

    '''
    # Initially monkeypatch the _resolve_function_space so that it's a nop
    with monkeypatch.context() as monkey:
        monkey.setattr(LFRicInvoke, "_resolve_function_spaces",
                       lambda _1: None)
        _, invoke = get_invoke(test_file, idx=0, api=TEST_API, dist_mem=True)
        kernels = invoke.schedule.walk(Kern)
        kern = kernels[kern_idx]
        for arg in arg_spaces:
            assert kern.args[arg[0]].function_space.orig_name == arg[1]
    # Now call the actual method and check the function spaces.
    invoke._resolve_function_spaces()
    for arg in arg_spaces:
        assert kern.args[arg[0]].function_space.orig_name == arg[2]
