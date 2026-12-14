# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Tests for the shared branching interface."""

import pytest

from psyclone.psyir.nodes import BranchingNode, DataNode, IfBlock, SelectType


@pytest.mark.parametrize("with_default", [False, True])
@pytest.mark.parametrize("kind", ["if", "select"])
def test_branch_interface(fortran_reader, kind, with_default):
    """Expose branch schedules, evaluated expression and exhaustive
    alternatives."""
    if kind == "if":
        construct = "if (i > 0) then\n i = 1\n"
        if with_default:
            construct += "else\n i = 2\n"
        construct += "end if"
        node_type = IfBlock
    else:
        construct = "select type(a)\n type is(integer)\n i = 1\n"
        if with_default:
            construct += "class default\n i = 2\n"
        construct += "end select"
        node_type = SelectType
    tree = fortran_reader.psyir_from_source(
        f"subroutine test(a, i)\nclass(*) :: a\ninteger :: i\n"
        f"{construct}\nend subroutine")
    node = tree.walk(node_type)[0]
    assert isinstance(node, BranchingNode)
    assert isinstance(node.discriminant, DataNode)
    assert node.is_exhaustive is with_default
    assert len(node.branches) == 1 + with_default
    assert [branch.children[0].rhs.value for branch in node.branches] == (
        ["1", "2"] if with_default else ["1"])
    if kind == "if":
        assert node.branches[0] is node.if_body
        assert node.discriminant is node.condition
        if with_default:
            assert node.branches[1] is node.else_body
    else:
        assert node.discriminant is node.selector
        assert all(branch is guard.body for branch, guard
                   in zip(node.branches, node.children[1:]))
