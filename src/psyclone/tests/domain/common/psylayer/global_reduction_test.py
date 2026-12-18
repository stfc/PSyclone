# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Performs py.test tests on the GlobalReduction class. '''

import pytest

from psyclone.core import AccessType
from psyclone.domain.common.psylayer import GlobalReduction
from psyclone.domain.lfric import LFRicLoop
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.nodes import Literal
from psyclone.psyir.symbols import ScalarType
from psyclone.tests.utilities import get_invoke
from psyclone.utils import colored


def test_globalreduction_node_str_and_dag_name():
    '''test the node_str and dag_name methods in the GlobalReduction class. The
    simplest way to do this is to use an LFRic builtin example which contains a
    scalar Argument and then use that to construct a GlobalReduction.

    '''
    _, invoke = get_invoke("15.9.1_X_innerproduct_Y_builtin.f90",
                           api="lfric",
                           dist_mem=True, idx=0)
    gsum = None
    for child in invoke.schedule.children:
        if isinstance(child, GlobalReduction):
            gsum = child
            break
    assert gsum
    gred = GlobalReduction(gsum.scalar)
    output = gred.node_str()
    expected_output = (colored("GlobalReduction", GlobalReduction._colour) +
                       "[scalar='asum']")
    assert expected_output in output
    assert gred.dag_name == "GlobalReduction(asum)_0"


def test_globalreduction_children_validation():
    '''Test that a GlobalReduction does not accept any children.'''
    _, invoke = get_invoke("15.9.1_X_innerproduct_Y_builtin.f90", api="lfric",
                           idx=0, dist_mem=True)
    gsum = None
    for child in invoke.schedule.children:
        if isinstance(child, GlobalReduction):
            gsum = child
            break
    with pytest.raises(GenerationError) as excinfo:
        gsum.addchild(Literal("2", ScalarType.integer_type()))
    assert ("Item 'Literal' can't be child 0 of 'LFRicGlobalSum'. "
            "LFRicGlobalSum is a LeafNode and doesn't accept children."
            in str(excinfo.value))


def test_globalsum_nodm_error():
    ''' Check that an instance of the GlobalReduction class raises an
    exception if it is instantiated with no distributed memory enabled
    (dm=False). We use the LFRic API to test this.

    '''
    # Get an instance of a real scalar
    _, invoke = get_invoke("1.9_single_invoke_2_real_scalars.f90",
                           api="lfric", dist_mem=False, idx=0)
    schedule = invoke.schedule
    loop = schedule.walk(LFRicLoop)[0]
    kernel = loop.loop_body[0]
    argument = kernel.arguments.args[0]
    with pytest.raises(GenerationError) as err:
        _ = GlobalReduction(argument)
    assert ("Refusing to create a GlobalReduction object because "
            "distributed memory is not enabled (dm=False)."
            in str(err.value))


def test_globalreduction_unsupported_argument():
    ''' Check that an instance of the GlobalReduction class raises an
    exception for an unsupported argument type. '''
    # Get an instance of a non-scalar argument
    _, invoke = get_invoke("1.6.1_single_invoke_1_int_scalar.f90",
                           api="lfric", dist_mem=True, idx=0)
    schedule = invoke.schedule
    loop = schedule.walk(LFRicLoop)[0]
    kernel = loop.loop_body[0]
    argument = kernel.arguments.args[0]
    with pytest.raises(InternalError) as err:
        _ = GlobalReduction(argument)
    assert ("GlobalReduction.init(): the 'scalar' argument should be a "
            "scalar but found argument of type 'gh_field'." in str(err.value))


def test_globalreduction_arg():
    ''' Check that the global-reduction argument is defined as gh_readwrite and
    points to the GlobalReduction node '''
    _, invoke = get_invoke("15.14.3_sum_setval_field_builtin.f90",
                           api="lfric", idx=0, dist_mem=True)
    schedule = invoke.schedule
    glob_sum = schedule.walk(GlobalReduction)[0]
    glob_sum_arg = glob_sum.scalar
    assert glob_sum_arg.access == AccessType.READWRITE
    assert glob_sum_arg.call == glob_sum


def test_globalreduction_args():
    '''Test that the globalreduction class args method returns the appropriate
    argument '''
    _, invoke = get_invoke("15.14.3_sum_setval_field_builtin.f90",
                           api="lfric", dist_mem=True, idx=0)
    schedule = invoke.schedule
    global_sum = schedule.walk(GlobalReduction)[0]
    assert len(global_sum.args) == 1
    assert global_sum.args[0] == global_sum.scalar


def test_globalreduction_reference_accesses():
    '''Test the reference_accesses method returns the appropriate
    information for a GlobalReduction.'''
    _, invoke = get_invoke("15.14.3_sum_setval_field_builtin.f90",
                           api="lfric", dist_mem=True, idx=0)
    schedule = invoke.schedule
    global_sum = schedule.walk(GlobalReduction)[0]
    vam = global_sum.reference_accesses()
    if len(vam.all_data_accesses) != 1:
        pytest.xfail(reason="Issue #3346: the scalar to be updated by a "
                     "GlobalReduction is held in a bespoke '_scalar' "
                     "property.")
    assert list(vam) == ["TODO #3346"]


def test_globalreduction_accesses():
    '''Test the next/previous_accesses methods return an empty list
    for a GlobalReduction.'''
    _, invoke = get_invoke("15.14.3_sum_setval_field_builtin.f90",
                           api="lfric", dist_mem=True, idx=0)
    schedule = invoke.schedule
    global_sum = schedule.walk(GlobalReduction)[0]
    assert global_sum.next_accesses() == []
    assert global_sum.previous_accesses() == []
