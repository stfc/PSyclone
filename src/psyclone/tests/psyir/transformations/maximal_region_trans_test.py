# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''This module contains the tests for the MaximalRegionTrans.'''

import pytest

from psyclone.psyGen import Transformation
from psyclone.psyir.nodes import (
    Assignment,
    IfBlock,
    Loop,
    Node,
    OMPParallelDirective,
    Routine,
    SelectType,
)
from psyclone.psyir.transformations import (
    MaximalRegionTrans,
    OMPLoopTrans,
    OMPParallelTrans,
    TransformationError,
)


class MaxParTrans(MaximalRegionTrans):
    ''' Dummy class to test MaxParallelRegionTrans' functionality. '''
    # The apply function will do OMPParallelTrans around allowed regions.
    _transformation = OMPParallelTrans
    _SUB_TRANSFORMATIONS = [OMPParallelTrans]
    # We're only allowing assignment because its straightforward to test with.
    _allowed_contiguous_statements = (Assignment, )
    # Should parallelise any found region that contains an assignment.
    _required_nodes = (Assignment, )


@pytest.mark.parametrize(
    "statement,expected",
    [
        ("i = 1", True),
        ("call a_function()", False),
        ("do i = 1, 100\nj = j + 1\nend do", True),
        ("do i = 1, 100\ncall a_function()\nend do", False),
        ("if (.true.) then\nj=3\nend if", True),
        ("if(.true.) then\nj=3\nelse\nj=3\nend if", True),
        ("if(.true.) then\ncall a_function()\nelse\nj=3\nendif", False),
        ("if(.true.) then\nj=3\nelse\ncall a_function()\nendif", False),
    ]
)
def test_can_be_in_region(fortran_reader, statement, expected):
    '''Test the _can_be_in_region function of MaxParallelRegionTrans.'''
    code = f"""
    subroutine test
        use some_module
        integer :: i, j
        {statement}
    end subroutine test
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    trans = MaxParTrans()
    assert trans._can_be_in_region(routine.children[0], []) == expected


@pytest.mark.parametrize(
    "body,expected",
    [
        ("i = 1", True),
        ("call some_func", False)
    ]
)
def test_can_be_in_region_select_type(fortran_reader, body, expected):
    '''Test the _can_be_in_region functionality of MaxParallelRegionTrans when
    the code contains a SelectType node.'''
    code = f"""
    subroutine test
    use some_module
    class(*) :: a
    integer :: i, j

    select type(a)
        type is(integer)
        {body}
    end select
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    trans = MaxParTrans()
    assert trans._can_be_in_region(routine.children[0], []) == expected


def test_validate(fortran_reader):
    '''Test the validate function of MaxParallelRegionTrans.'''
    code = """
    subroutine test
    integer :: i, j
    i = 1
    j = 1
    k = i + 1
    if(.true.) then
        k = i + j
    end if
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    trans = MaxParTrans()
    # Validate should allow us to give the full children
    trans.validate(routine.children)

    # Validate should not allow non consecutive children
    with pytest.raises(TransformationError) as err:
        trans.validate([routine.children[0], routine.children[2]])
    assert ("Children are not consecutive children of one parent: child "
            "'k = i + 1' has position 2, but previous child had position 0."
            in str(err.value))

    # Validate should not allow children of different parents.
    with pytest.raises(TransformationError) as err:
        trans.validate([routine.children[0],
                        routine.children[3].if_body.children[0]])
    assert ("Error in MaxParTrans transformation: supplied nodes are not "
            "children of the same parent" in str(err.value))

    # Parent validation also rejects expressions outside a Schedule.
    with pytest.raises(TransformationError,
                       match="Cannot apply transformation to the immediate"):
        trans.validate(routine.children[3].condition)

    # Parent validation must enforce excluded node types too.
    trans.excluded_node_types = (Assignment,)
    with pytest.raises(TransformationError,
                       match="Nodes of type 'Assignment' cannot be enclosed"):
        trans.validate(routine.children)
    trans.validate(routine.children, node_type_check=False)


def test_apply(fortran_reader):
    '''Test the apply function of MaxParallelRegionTrans.'''
    code = """
    subroutine test
    use some_module
    integer :: i, j
    i = 1
    j = 1
    call a_function()
    if(.true.) then
        i = 1
    end if
    j = 1
    end subroutine test
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    mtrans = MaxParTrans()
    mtrans.apply(routine)
    # The result should be two OMPParallelDirectives, one containing
    # i = 1 and j = 1, and another containing the IFBlock and the second j = 1
    dirs = routine.walk(OMPParallelDirective)
    assert len(dirs) == 2

    assert len(dirs[0].dir_body.children) == 2
    assert dirs[0].dir_body.children[0].debug_string() == "i = 1\n"
    assert dirs[0].dir_body.children[1].debug_string() == "j = 1\n"

    assert isinstance(dirs[1].dir_body.children[0], IfBlock)
    assert dirs[1].dir_body.children[1].debug_string() == "j = 1\n"

    code = """subroutine x
    integer :: i, j, k, l

    i = 1
    j = 2
    k = 3
    l = 4
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    assigns = psyir.walk(Assignment)
    mtrans.apply(assigns)
    assert len(psyir.walk(OMPParallelDirective)) == 1
    pdir = psyir.walk(OMPParallelDirective)[0]
    # All the assignments should be in the parallel directive.
    for assign in assigns:
        assert assign.parent.parent is pdir

    code = """subroutine x
    integer :: i, j, k, l

    i = 1
    do j = 2, 3
        k = 1
    end do
    if (j == 2) then
      k = 4
    end if
    do while(j < 3)
        j = j + 1
    end do
    i = 4
    end subroutine x
    """
    psyir = fortran_reader.psyir_from_source(code)
    nodes = psyir.walk(Routine)[0].children[:]
    mtrans.apply(nodes)
    assert len(psyir.walk(OMPParallelDirective)) == 1
    pdir = psyir.walk(OMPParallelDirective)[0]
    # All of the blocks here should be in the same ParallelDirective
    for node in nodes:
        assert node.parent.parent is pdir

    code = """subroutine x
    use some_mod
    integer :: i

    i = 1
    call something()
    i = 2
    end subroutine x"""
    psyir = fortran_reader.psyir_from_source(code)
    nodes = psyir.walk(Routine)[0].children[:]
    mtrans.apply(nodes)
    pdirs = psyir.walk(OMPParallelDirective)
    assert len(pdirs) == 2
    # All of the blocks here should be in the same ParallelDirective
    assert nodes[0].parent.parent is pdirs[0]
    assert not nodes[1].ancestor(OMPParallelDirective)
    assert nodes[2].parent.parent is pdirs[1]

    code = """subroutine x
    use some_mod
    integer :: i, j

    if(i == 1) then
        call something()
        i = 2
    else
        i = 3
    end if

    do i = 1,5
       call something()
       j = 2
    end do

    do while(j == 3)
      call something()
      j = j + 2
    end do
    end subroutine x"""
    # Each of the nodes should contain OMPParallels inside them and there
    # should be no top level OMPParallelDirective
    psyir = fortran_reader.psyir_from_source(code)
    nodes = psyir.walk(Routine)[0].children[:]
    mtrans.apply(nodes)
    assert len(psyir.walk(OMPParallelDirective)) == 4
    assert len(nodes[0].walk(OMPParallelDirective)) == 2
    assert len(nodes[0].if_body.children) == 2
    assert isinstance(nodes[0].if_body.children[1], OMPParallelDirective)
    assert isinstance(nodes[0].else_body.children[0], OMPParallelDirective)

    # Test it works for a select type correctly.
    code = """subroutine test
    use some_mod
    class(*) :: a
    integer :: i

    i = 1

    select type(a)
        type is(integer)
            i = 1
        class default
            i = 1
    end select

    select type(a)
        type is(integer)
            i = 1
        class default
            call abc()
    end select

    i = 1

    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    nodes = psyir.walk(Routine)[0].children[:]
    mtrans.apply(nodes)
    nodes = psyir.walk(Routine)[0]
    assert len(psyir.walk(OMPParallelDirective)) == 3
    assert isinstance(nodes.children[0], OMPParallelDirective)
    # Second node is a seelct type where the first typeguard has a parallel
    # and the second does not.
    assert isinstance(nodes.children[1], SelectType)
    selt = nodes.children[1]
    assert isinstance(selt.children[1].body.children[0], OMPParallelDirective)
    assert not isinstance(selt.children[2].body.children[0],
                          OMPParallelDirective)
    # Last node is a parallel again
    assert isinstance(nodes.children[2], OMPParallelDirective)

    # Dummy class to test failing validation.
    class Faketrans(Transformation):
        '''Dummy transformation to test failing validation.'''
        def __init__(self, *args, **kwargs):
            super().__init__(*args, **kwargs)
            self._validate_count = 0

        def validate(self, node, **kwargs):
            if self._validate_count < 1:
                self._validate_count = self._validate_count + 1
                return
            raise TransformationError("")

        def apply(self, node, **kwargs):
            self._validate_count = 0
            OMPParallelTrans().apply(node, **kwargs)

    class OneParTrans(MaximalRegionTrans):
        '''Dummy MaximalRegionTrans that uses our FakeTrans'''
        _transformation = Faketrans
        _SUB_TRANSFORMATIONS = [Faketrans]
        _allowed_contiguous_statements = (Assignment, )
        _required_nodes = (Assignment, )

    code = """subroutine x
    use some_mod
    integer :: i, j

    if(i == 1) then
        call something()
        i = 2
    else
        i = 3
    end if

    do i = 1,5
       call something()
       j = 2
    end do

    do while(j == 3)
      call something()
      j = j + 2
    end do
    end subroutine x"""
    # Each of the nodes should contain OMPParallels inside them and there
    # should be no top level OMPParallelDirective
    psyir = fortran_reader.psyir_from_source(code)
    nodes = psyir.walk(Routine)[0].children[:]
    mtrans = OneParTrans()
    mtrans.apply(nodes)
    # Validate fails on all but the first try so we only get one resulting
    # OMPParallelDirective
    assert len(psyir.walk(OMPParallelDirective)) == 1


def test_validation_failure_during_compute_transformable_sections(
    fortran_reader
):
    '''Test that if validation fails during compute transformable section
    we still get a section containing the nodes that did pass validation.'''

    # Create a transformation which fails validation if the lhs symbol's name
    # for the assignment isn't a
    # Dummy class to test failing validation.
    class Faketrans(Transformation):
        '''Dummy transformation to test failing validation.'''
        def validate(self, node_list: list[Assignment], **kwargs):
            for node in node_list:
                if node.lhs.symbol.name != "a":
                    raise TransformationError("Isn't a")

        def apply(self, node: Assignment, **kwargs):
            OMPParallelTrans().apply(node, **kwargs)

    class OneParTrans(MaximalRegionTrans):
        '''Dummy MaximalRegionTrans that uses our FakeTrans'''
        _transformation = Faketrans
        _SUB_TRANSFORMATIONS = [Faketrans]
        _allowed_contiguous_statements = (Assignment, )
        _required_nodes = (Assignment, )

    code = """subroutine test
    integer :: a
    integer :: b

    a = 1
    b = 2
    a = 3
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.walk(Routine)[0]
    nodes = routine.children[:]
    mtrans = OneParTrans()
    mtrans.apply(nodes)
    assert len(psyir.walk(OMPParallelDirective)) == 2
    assert isinstance(routine.children[0], OMPParallelDirective)
    assert isinstance(routine.children[1], Assignment)
    assert isinstance(routine.children[2], OMPParallelDirective)


def test_apply_force_private(fortran_reader):
    '''Test the apply function of MaxParallelRegionTrans
       with force privates.'''
    code = """subroutine x
    integer :: i, ii, k, l, block
    integer :: array_l(8)
    block = 2
    do ii = 1, 4
        do k = 4, 1, -1
            l = 0
            do i = ii, min(ii+block -1, 4)
                l = l + 1
                array_l(l) = 1 + 2
            end do
        end do
    end do
    end subroutine x
    """
    psyir = fortran_reader.psyir_from_source(code)
    # Apply loop_trans to all the loops possible.
    ltrans = OMPLoopTrans(omp_schedule="static")
    ltrans.apply(
        psyir.walk(Loop)[0],
        ignore_dependencies_for=["array_l"],
        nowait=True)
    # Apply maximum transformation to code
    mtrans = MaxParTrans()
    routine = psyir.walk(Routine)
    # Note, i, ii, k, l seem to be set as first private
    mtrans.apply(routine, force_private=["i", "ii", "k", "l", "array_l"])
    # assertions
    assert len(psyir.walk(OMPParallelDirective)) == 1
    nodes = psyir.walk(Routine)[0].children[:]
    assert isinstance(nodes[0], OMPParallelDirective) is True
    pdir = nodes[0]
    assert len(pdir.explicitly_private_symbols) == 5


def test_full_region_doesnt_meet_minimum_rules_compute_transformable_section(
    fortran_reader
):
    '''Test that if the full region validates but doesn't meet the
    requirements for _satisfies_minimum_region_rules then the returned
    list is empty.'''
    code = """subroutine x
    integer :: i, ii, k, l, block
    integer :: array_l(8)
    block = 2
    do ii = 1, 4
        do k = 4, 1, -1
            l = 0
            do i = ii, min(ii+block -1, 4)
                l = l + 1
                array_l(l) = 1 + 2
            end do
        end do
    end do
    end subroutine x
    """
    psyir = fortran_reader.psyir_from_source(code)
    # Apply loop_trans to all the loops possible.
    ltrans = OMPLoopTrans(omp_schedule="static")
    ltrans.apply(
        psyir.walk(Loop)[0],
        ignore_dependencies_for=["array_l"],
        nowait=True)

    # Create a transformation that always validates correctly
    class TestTrans(Transformation):
        '''Dummy transformation that never fails validation.'''

        def validate(self, nodes, **kwargs):
            pass

        def apply(self, nodes, **kwargs):
            pass

    # Create a region transformation that has a custom
    # _satisfies_minimum_region_rules function that the
    # input code will fail.
    class TestRegTrans(MaximalRegionTrans):
        ''' Dummy class to test MaxParallelRegionTrans' functionality. '''
        # The apply function will do OMPParallelTrans around allowed regions.
        _transformation = TestTrans
        _SUB_TRANSFORMATIONS = [TestTrans]
        # We're allowing any Node.
        _allowed_contiguous_statements = (Node, )
        # Should parallelise any found region.
        _required_nodes = (Node, )

        def _satisfies_minimum_region_rules(self, node_list):
            ''' Arbitrarily the node list needs to be size 100 for this
            MaximalRegionTrans.'''
            return len(node_list) > 100

    mtrans = TestRegTrans()
    routine = psyir.walk(Routine)[0]
    rval = mtrans._compute_transformable_sections(routine.children[:],
                                                  TestTrans(), {})
    assert len(rval) == 0


def test_satisfies_minimum_region_rules_failure(fortran_reader,
                                                fortran_writer):
    '''Tests that the _satisfies_minimum_region_rules returns False when
    none of the _required_nodes are in the region, but True if there are any
    present.'''

    # Create a MaximalRegionTrans that allows any nodes, but requires at
    # least one Assignment.
    class MinRuleTrans(MaximalRegionTrans):
        ''' Dummy class to test MaxParallelRegionTrans' functionality. '''
        # The apply function will do OMPParallelTrans around allowed regions.
        _transformation = OMPParallelTrans
        _SUB_TRANSFORMATIONS = [OMPParallelTrans]
        # Any node is allowed.
        _allowed_contiguous_statements = (Node, )
        # Should parallelise any found region that contains an assignment.
        _required_nodes = (Assignment, )

    code = """subroutine test
    integer :: i, j, k

    if (i == 1) then
        print *, i
    else
        print *, j
    end if
    do i = 1, 100
       print *, j
    end do
    k = 3
    end subroutine test
    """
    psyir = fortran_reader.psyir_from_source(code)
    routine = psyir.children[0]
    trans = MinRuleTrans()

    # The IfBlock + Loop don't meet the _required_nodes check.
    assert not trans._satisfies_minimum_region_rules(routine.children[0:2])
    # All children together do meet the _required_nodes check.
    assert trans._satisfies_minimum_region_rules(routine.children[:])
