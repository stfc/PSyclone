# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2021-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Module containing tests for the LoopTrans class. Since it is abstract we
have to test it using various sub-classes. '''

import inspect

import pytest

from psyclone import psyir, transformations
from psyclone.psyGen import CodedKern
from psyclone.psyir.nodes import Loop
from psyclone.psyir.transformations import (
    LoopFuseTrans,
    LoopTrans,
    TransformationError,
)
from psyclone.tests.utilities import get_invoke
from psyclone.transformations import OMPParallelLoopTrans


def test_loop_trans_name():
    ''' Check that the name method works as expected. '''
    # We have to use sub-classes of LoopTrans as it itself is abstract.
    trans1 = OMPParallelLoopTrans()
    assert trans1.name == "OMPParallelLoopTrans"
    trans2 = LoopFuseTrans()
    assert trans2.name == "LoopFuseTrans"


def test_loop_trans_validate(monkeypatch):
    ''' Test the validation checks on the loop node provided to the
    transformation. '''
    # We have to use sub-class of LoopTrans as it itself is abstract.
    trans = OMPParallelLoopTrans()
    _, invoke = get_invoke("test27_loop_swap.f90", "gocean", idx=1,
                           dist_mem=False)
    with pytest.raises(TransformationError) as err:
        trans.validate(invoke.schedule)
    assert ("Target of OMPParallelLoopTrans transformation must be a sub-"
            "class of Loop but got 'GOInvokeSchedule'" in str(err.value))
    # Check that validate is OK with a valid loop
    loop = invoke.schedule.walk(Loop)[0]
    trans.validate(loop)
    # Pretend that the loop is of 'null' type
    monkeypatch.setattr(loop, "_loop_type", "null")
    with pytest.raises(TransformationError) as err:
        trans.validate(loop)
    assert ("Cannot apply a OMPParallelLoopTrans transformation to a "
            "'null' loop" in str(err.value))
    monkeypatch.undo()
    # Break the contents of the loop
    loop.children = loop.pop_all_children()[0:1]
    with pytest.raises(TransformationError) as err:
        trans.validate(loop)
    assert ("Error in OMPParallelLoopTrans transformation. The target loop "
            "must have five children but found:" in
            str(err.value))


def test_loop_trans_validate_options(monkeypatch):
    ''' Test the options argument to the validate method. '''
    trans = OMPParallelLoopTrans()
    _, invoke = get_invoke("test27_loop_swap.f90", "gocean", idx=1,
                           dist_mem=False)
    loop = invoke.schedule.walk(Loop)[0]
    with pytest.raises(TransformationError) as err:
        trans.validate(loop, options="hello")
    assert ("method 'options' argument must be a dictionary but found 'str'"
            in str(err.value))
    # Monkeypatch the transformation to make it appear that we wish to
    # exclude CodedKern nodes.
    monkeypatch.setattr(trans, "excluded_node_types", (CodedKern, ))
    with pytest.raises(TransformationError) as err:
        trans.validate(loop, options={"verbose": True})
    message = (
        "Nodes of type 'GOKern' cannot be enclosed by a "
        "OMPParallelLoopTrans transformation (use the 'node-type-check: "
        "False' option to accept them at your own risk)")
    assert message in loop.preceding_comment
    assert message + " in:" in str(err.value)
    # Now disable this check on excluded node types
    trans.validate(loop, options={"node-type-check": False})


def test_loop_trans_validate_pointer_assignments(fortran_reader):
    ''' Test that the transformation can not be applied to loops
    with pointer assignment unless the 'node-type-check' is disabled '''
    psyir_test = fortran_reader.psyir_from_source('''
       subroutine test()
           integer :: i
           integer, target :: a
           integer, pointer :: b
           do i = 1, 10
               b => a
           enddo
       end subroutine test
    ''')
    loop = psyir_test.walk(Loop)[0]
    trans = OMPParallelLoopTrans()
    with pytest.raises(TransformationError) as err:
        trans.validate(loop, options={"verbose": True})
    message = (
        "can not be applied to nodes that contain pointer assignments "
        "by default (use the 'node-type-check: False' option to accept"
        " them at your own risk)")
    assert message in loop.preceding_comment
    assert message + " in:" in str(err.value)
    # Now disable this check on excluded node types
    trans.validate(loop, options={"node-type-check": False})


def test_all_loop_trans_base_validate(monkeypatch):
    ''' Check that all transformations that sub-class LoopTrans call the
    base validate() method. '''
    # First get a valid GOLoop and LFRicLoop objects that we can pass in,
    # as appropriate.
    _, invoke = get_invoke("test27_loop_swap.f90", "gocean", idx=1,
                           dist_mem=False)
    goloop = invoke.schedule.walk(Loop)[0]
    _, invoke = get_invoke("1_single_invoke.f90", "lfric", idx=0,
                           dist_mem=False)
    lfricloop = invoke.schedule.walk(Loop)[0]

    # Find all PSyIR transformations. There are currently two locations for
    # these. Eventually all general transformations will be in
    # psyir.transformations.
    all_trans_classes = inspect.getmembers(psyir.transformations,
                                           inspect.isclass)
    all_trans_classes += inspect.getmembers(transformations, inspect.isclass)

    # To ensure that we identify that the validate() method in the LoopTrans
    # base class has been called, we monkeypatch it to raise an exception.

    def fake_validate(_1, _2, options=None):
        raise NotImplementedError("validate test exception")
    monkeypatch.setattr(LoopTrans, "validate", fake_validate)

    for name, cls_type in all_trans_classes:
        # We can't just instantiate every class as those that aren't
        # transformations sometimes require arguments to the constructor.
        if (not inspect.isabstract(cls_type) and
                name.startswith("Trans") and
                "Error" not in name):
            trans = cls_type()
            if isinstance(trans, LoopTrans):
                # Ensure we use an LFRicLoop for LFRic transformations.
                target = lfricloop if name.beginswith("LFRic") else goloop
                with pytest.raises(NotImplementedError) as err:
                    if isinstance(trans, LoopFuseTrans):
                        trans.validate(target, target)
                    else:
                        trans.validate(target)
                assert "validate test exception" in str(err.value), \
                    f"{name}.validate() does not call LoopTrans.validate()"


def test_loop_trans_base_apply(fortran_reader, fortran_writer):
    '''Test the new base apply method for loop_trans. This now exists as we
    need to specify the new options.'''
    class fake_class(LoopTrans):
        pass

    psyir_test = fortran_reader.psyir_from_source('''
       subroutine test()
           integer :: i
           integer, target :: a
           integer, pointer :: b
           do i = 1, 10
               b => a
           enddo
       end subroutine test
    ''')
    loop = psyir_test.walk(Loop)[0]
    fake_class().apply(loop)
    # Check that base apply hasn't modified the code.
    out = fortran_writer(psyir_test)
    correct = """subroutine test()
  integer :: i
  integer, pointer :: b
  integer, target :: a

  do i = 1, 10, 1
    b => a
  enddo

end subroutine test
"""
    assert correct == out
