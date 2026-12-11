# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

""" Performs py.test tests on the CodeBlock PSyIR node. """

import pytest
from fparser.common.readfortran import FortranStringReader
from fparser.two import Fortran2003
from fparser.two.utils import walk

from psyclone.configuration import Config
from psyclone.errors import GenerationError, InternalError
from psyclone.psyir.frontend.fortran import FortranReader
from psyclone.psyir.frontend.fortran_treesitter_reader import (
    FortranTreeSitterReader,
)
from psyclone.psyir.frontend.fparser2 import Fparser2Reader
from psyclone.psyir.nodes import Assignment, Reference, Schedule
from psyclone.psyir.nodes.codeblock import (
    CodeBlock,
    Fparser2CodeBlock,
    TreeSitterCodeBlock,
)
from psyclone.utils import colored


def test_codeblock_annotations():
    '''The constructor accepts user-defined annotation tags.'''
    node = CodeBlock([], CodeBlock.Structure.STATEMENT,
                     annotations=["user_tag", "psy-data-start", 42])
    assert node.annotations == ["user_tag", "psy-data-start", 42]


def test_codeblock_create():
    """ Check the create method of the Code Block class."""

    # The generic create works like a factory that creates the appropriate
    # CodeBlock subclass looking at the selected parser by default is fparser2
    cb = CodeBlock.create("3 + 3", partial_code="expression")
    assert isinstance(cb, Fparser2CodeBlock)
    assert "3 + 3" in cb.get_fortran_lines()
    assert cb.get_symbol_names() == []

    cb = CodeBlock.create("a => b", partial_code="pointer_assignment")
    assert isinstance(cb, Fparser2CodeBlock)
    assert "a => b" in cb.get_fortran_lines()

    # Use a different fronted value
    Config.get()._frontend = "newfrontend"
    with pytest.raises(InternalError) as err:
        cb = CodeBlock.create("3 + 3", partial_code="expression")
    assert ("The 'newfrontend' frontend does not have an associated CodeBlock "
            "subclass" in str(err.value))

    # Use the treesitter frontend (the frontend doesn't support partial
    # expressions yet, but it gets an appropriate error)
    Config.get()._frontend = "treesitter"
    cb = CodeBlock.create("program test\nend program\n")
    assert isinstance(cb, TreeSitterCodeBlock)
    with pytest.raises(ValueError) as err:
        cb = CodeBlock.create("3 + 3", partial_code="expression")
    assert "Syntax Error found at line 1: 3 + 3" in str(err.value)
    with pytest.raises(ValueError) as err:
        cb = CodeBlock.create("a => b", partial_code="pointer_assignment")
    assert "Syntax Error found at line 1: a => b" in str(err.value)


def test_codeblock_node_str():
    """ Check the node_str method of the Code Block class."""
    cblock = CodeBlock([], CodeBlock.Structure.EXPRESSION)
    coloredtext = colored("CodeBlock", CodeBlock._colour)
    output = cblock.node_str()
    assert coloredtext+"[" in output
    assert "]" in output


def test_codeblock_can_be_printed():
    """Test that a CodeBlock instance can always be printed (i.e. is
    initialised fully)"""
    cblock = CodeBlock([], "dummy")
    assert "CodeBlock[" in str(cblock)
    assert "]" in str(cblock)


def test_codeblock_constructor_and_getastnodes():
    """Test that the parse_tree_nodes method of a CodeBlock instance returns
    a copy of the list of nodes from the original AST that are associated with
    this code block.

    For simplicity we use a list of strings rather than an AST.

    """
    original = ["hello", "there"]
    cblock = Fparser2CodeBlock(original, CodeBlock.Structure.EXPRESSION)
    result = cblock.parse_tree_nodes
    assert result == original
    # Check that the list is a copy not a reference.
    assert result is not original

    # If only one element is provided, this is added to a list
    original = 3
    cblock = Fparser2CodeBlock(original, CodeBlock.Structure.EXPRESSION)
    assert cblock.parse_tree_nodes == [3]


@pytest.mark.parametrize("structure", [CodeBlock.Structure.STATEMENT,
                                       CodeBlock.Structure.EXPRESSION])
def test_codeblock_structure(structure):
    """Check that the structure property in the CodeBlock class is set to
    the provided value.

    """
    cblock = CodeBlock([], structure)
    assert cblock.structure == structure


def test_codeblock_children_validation():
    """Test that children added to CodeBlock are validated. CodeBlock does
    not accept any children.

    """
    cblock = CodeBlock([], "dummy")
    with pytest.raises(GenerationError) as excinfo:
        cblock.addchild(CodeBlock([], "dummy2"))
    assert ("Item 'CodeBlock' can't be child 0 of 'CodeBlock'. The valid "
            "format is: '[Reference]*'.") in str(excinfo.value)


def test_abstract_methods():
    """ Test that the abstract methods of CodeBlock raise a NotImplementedError
    (to simplify other tests they still work when there is no associated parse
    tree) """
    # If there is no associated parse_tree, the methods return a falsy value
    cblock = CodeBlock([], "dummy")
    assert not cblock.get_symbol_names()
    assert not cblock.has_potential_control_flow_jump()
    assert not cblock.get_fortran_lines()

    # But if there is one, the node will need to be subclassed to properly
    # interpret the meaning of the ast
    cblock._parse_tree_nodes = ["something"]
    with pytest.raises(NotImplementedError) as err:
        _ = cblock.get_symbol_names()
    assert "Use appropriate CodeBlock subclass" in str(err.value)
    with pytest.raises(NotImplementedError) as err:
        _ = cblock.has_potential_control_flow_jump()
    assert "Use appropriate CodeBlock subclass" in str(err.value)
    with pytest.raises(NotImplementedError) as err:
        _ = cblock.get_fortran_lines()
    assert "Use appropriate CodeBlock subclass" in str(err.value)


def test_codeblock_get_fortran_lines():
    """
    Test the get_fortran_lines method for fparser and treesiteer codeblocks.

    (These should be the same to guarantee identical outcomes with both
    frontends)
    """
    code = "\nsubroutine mytest\nend subroutine"
    tree = Fparser2Reader(free_form=True).generate_parse_tree_from_source(code)
    block = Fparser2CodeBlock(tree.children, CodeBlock.Structure.STATEMENT)
    assert isinstance(block.get_fortran_lines(), list)
    assert "SUBROUTINE mytest" in block.get_fortran_lines()
    assert "END SUBROUTINE" in block.get_fortran_lines()

    tree = FortranTreeSitterReader().generate_parse_tree_from_source(code)
    block = TreeSitterCodeBlock(tree, CodeBlock.Structure.STATEMENT)
    assert isinstance(block.get_fortran_lines(), list)
    assert "subroutine mytest" in block.get_fortran_lines()
    assert "end subroutine" in block.get_fortran_lines()


def test_codeblock_get_symbol_names_and_representative_references(parser):
    """Test that the get_symbol_names methods returns the names of the symbols
    used inside the CodeBlock. This is slightly subtle as we have to avoid
    any labels and structure accessors names. Also check that this information
    is used to create the appropriate symbols and representative references."""
    reader = FortranStringReader("""
    subroutine mytest
      myloop: DO i = 1, 10
        a = b + sqrt(c)
        myifblock: IF(this_is_true%really_true(nested%field)%for_real)THEN
          EXIT myloop
        ELSE IF(that_is_true)THEN myifblock
          write(*,*) "Bye"
        ELSE myifblock
          write(*,*) "hello"
        END IF myifblock
      END DO myloop
    end subroutine mytest""")
    prog = parser(reader)
    scope = Schedule()
    block = Fparser2CodeBlock(prog.children, CodeBlock.Structure.STATEMENT,
                              parent=scope)
    sym_names = block.get_symbol_names()
    refs = block.walk(Reference)

    # Check that all refs are immediate children of the codeblock
    for ref in refs:
        assert ref.parent is block

    # Check strings that are symbols
    for name in ['a', 'b', 'c', 'i', 'mytest', 'this_is_true', 'nested',
                 'that_is_true']:
        # The name is reported by get_symbol_names
        assert name in sym_names
        # It has been added to the scope
        symbol = scope.symbol_table.lookup(name)
        # There is a virtual reference to it
        assert Reference(symbol) in refs
    # The 8 symbols mentioned above, this also checks references to the same
    # symbol are not repeated, e.g. 'mytest'
    assert len(refs) == 8

    # Check strings that are not symbols, e.g. keywords, labels, accessors
    for name in ['subroutine', 'sqrt', 'myloop', 'myifblock',
                 'really_true', 'for_real', 'field']:
        assert name not in sym_names
        assert scope.symbol_table.lookup(name, otherwise=None) is None


@pytest.mark.parametrize("component, expected", [
    ("self%field", {"self"}),
    ("self%fields(index)%field", {"self", "index"}),
    ("self%fields(indices%value)%field", {"self", "indices"})])
def test_codeblock_constructor_component_symbols(component, expected):
    '''Constructor components are not symbols, but their indices are.'''
    # The DataRef inside a constructor are Proc_Component_Ref
    scope = Schedule()
    block = CodeBlock.create(
        f"invoke({component}, 1.0)", partial_code="expression",
        parent=scope)

    # Sanity check that the expression has a Proc_Component_Ref
    assert walk(block.parse_tree_nodes, Fortran2003.Proc_Component_Ref)

    # The top-level constructor is also a symbol name
    expected = expected | {"invoke"}
    assert set(block.get_symbol_names()) == expected

    # Only the symbols are declared and inserted as a Reference child
    assert {ref.symbol.name for ref in block.walk(Reference)} == expected
    assert {symbol.name for symbol in scope.symbol_table.symbols} == expected


def test_codeblock_get_symbol_names_comments_and_directives():
    """
    Test that Codeblock.get_symbol_names returns any symbols in directives.
    """
    code = """
    subroutine mytest
    integer :: i, j, is

    !$ompx dir private(i)
    i = i + 1
    !dir$ omp private(j)
    i = j + 1
    ! Here is a comment
    end subroutine"""

    reader = FortranReader(ignore_comments=False,
                           ignore_directives=False,
                           last_comments_as_codeblocks=True)
    psyir = reader.psyir_from_source(code)
    block = psyir.walk(CodeBlock)
    sym_names = set(block[0].get_symbol_names()).union(
                    set(block[1].get_symbol_names()))
    assert "i" in sym_names
    assert "j" in sym_names
    assert "omp" not in sym_names
    assert "dir" not in sym_names
    assert "private" not in sym_names
    block = psyir.walk(CodeBlock)[1]
    sym_names = block.get_symbol_names()
    assert "Here" not in sym_names
    assert "is" not in sym_names
    assert "a" not in sym_names
    assert "comment" not in sym_names


def test_codeblock_ref_accesses(parser):
    """Test that the reference_accesses() method works as expected.

    TODO #2863 - accesses within a CodeBlock should really be marked as
    AccessType.UNKNOWN but are currently always READWRITE. Also, calls to
    Fortran intrinsics are not captured.

    """
    reader = FortranStringReader("""
    subroutine mytest
      that_is_true = .TRUE._bool_kind
      hello_str = char_kind_"hello"
      my_cmplx = (1.0_c_def, 1.0_b_def)
      myloop: DO i = 1, 10_i_def
        a = b + sqrt(c) + 1.0_r_def
        myifblock: IF(this_is_true)THEN
          EXIT myloop
        ELSE IF(that_is_true)THEN myifblock
          call my_routine()
          write(*,*) "Bye"
        ELSE myifblock
          write(*,*) "hello"
        END IF myifblock
      END DO myloop
    end subroutine mytest""")
    prog = parser(reader)
    block = Fparser2CodeBlock(
        prog.children, CodeBlock.Structure.STATEMENT)
    vam = block.reference_accesses()
    all_sigs = vam.all_signatures
    all_names = [sig.var_name for sig in all_sigs]
    assert "a" in all_names
    assert "i" in all_names
    # Check that the various precision symbols are included.
    assert "i_def" in all_names
    assert "r_def" in all_names
    assert "bool_kind" in all_names
    assert "char_kind" in all_names
    assert "c_def" in all_names
    assert "b_def" in all_names
    # The target of a CALL is included.
    assert "my_routine" in all_names
    # All signatures should be marked as READWRITE access.
    assert all(vam.has_read_write(sig) for sig in all_sigs)


def test_codeblock_equality(parser):
    """Test the __eq__ method of the Codeblock class."""
    reader = FortranStringReader("""
    subroutine mytest
        a = b + sqrt(c)
    end subroutine mytest""")
    prog = parser(reader)
    block = Fparser2CodeBlock(prog.children, CodeBlock.Structure.STATEMENT)
    block2 = Fparser2CodeBlock(prog.children, CodeBlock.Structure.STATEMENT)
    block3 = Fparser2CodeBlock(prog.children, CodeBlock.Structure.EXPRESSION)
    assert block == block2
    assert block != block3
    reader = FortranStringReader("""
    subroutine mytest
        a = b + c
    end subroutine mytest""")
    prog = parser(reader)
    block4 = Fparser2CodeBlock(prog.children, CodeBlock.Structure.STATEMENT)
    assert block != block4


def test_codeblock_has_potential_control_flow_jump(fortran_reader):
    """Test the has_potential_control_flow_jump function of the CodeBlock
    class."""

    code = """subroutine test()
    integer :: i
    GOTO 1234
    i = 1
    write(*,*) "Hello"
    do i = 1, 100
        EXIT
    end do
1234 i = 3
    end subroutine"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(CodeBlock)

    # GOTO statement
    assert codeblocks[0].has_potential_control_flow_jump()
    # Write statement
    assert not codeblocks[1].has_potential_control_flow_jump()
    # Exit statement
    assert codeblocks[2].has_potential_control_flow_jump()
    # labelled statement
    assert codeblocks[3].has_potential_control_flow_jump()


def test_codeblock_next_accesses(fortran_reader):
    """Test that the next_accesses method works correctly for CodeBlocks."""
    code = """subroutine test()
    integer :: i, j, k
    print *, i
    k = 0 ! Extra assignment to separate the CodeBlocks.
    print *, j, i
    j = 3
    i = 1
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(CodeBlock)
    assigns = psyir.walk(Assignment)
    accesses = codeblocks[0].next_accesses()
    assert len(accesses) == 1
    assert accesses[0] is codeblocks[1].children[1]
    accesses = codeblocks[1].next_accesses()
    assert len(accesses) == 2
    assert accesses[0] is assigns[1].lhs
    assert accesses[1] is assigns[2].lhs


def test_codeblock_previous_accesses(fortran_reader):
    """Test that the previous_accesses method works correctly for
    CodeBlocks."""
    code = """subroutine test()
    integer :: i, j, k
    i = 1
    j = 3
    print *, j, i
    k = 0 ! Extra assignment to separate the CodeBlocks.
    print *, i
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(CodeBlock)
    assigns = psyir.walk(Assignment)
    accesses = codeblocks[1].previous_accesses()
    assert len(accesses) == 1
    assert accesses[0] is codeblocks[0].children[1]
    accesses = codeblocks[0].previous_accesses()
    assert accesses[0] is assigns[1].lhs
    assert accesses[1] is assigns[0].lhs


def test_fparser_codeblock_contains_stmt(fortran_reader):
    """Test the contains_stmt works correctly for Fparser codeblocks."""
    # Purposely inlined to lazily load this module only when needed
    # pylint: disable=import-outside-toplevel
    from fparser.two import Fortran2003

    code = """subroutine test
    integer :: i

    print *, i
    GOTO 1234
    i = 0
    print *, i
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(Fparser2CodeBlock)
    # The first CodeBlock contains both a Print and Goto stmt.
    assert codeblocks[0]._contains_stmt((Fortran2003.Print_Stmt,
                                         Fortran2003.Stop_Stmt))
    assert not codeblocks[0]._contains_stmt(Fortran2003.Print_Stmt, only=True)
    # The second CodeBlock only contains a Print Stmt
    assert codeblocks[1]._contains_stmt(Fortran2003.Print_Stmt, only=False)
    assert codeblocks[1]._contains_stmt(Fortran2003.Print_Stmt, only=True)


def test_fparser_codeblock_contains_goto_stmt(fortran_reader):
    """Test the contains_goto_stmt function works correctly for Fparser
    codeblocks."""
    code = """subroutine test()
    integer :: i
    GOTO 1234
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(Fparser2CodeBlock)
    assert codeblocks[0].contains_goto_stmt()
    assert not codeblocks[1].contains_goto_stmt()


def test_fparser_codeblock_contains_cycle_stmt(fortran_reader):
    """Test the contains_cycle_stmt function works correctly for Fparser
    codeblocks."""
    code = """subroutine test()
    integer :: i
    do i = 1, 100
        CYCLE
    end do
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(Fparser2CodeBlock)
    assert codeblocks[0].contains_cycle_stmt()
    assert not codeblocks[1].contains_cycle_stmt()


def test_fparser_codeblock_contains_exit_stmt(fortran_reader):
    """Test the contains_exit_stmt function works correctly for Fparser
    codeblocks."""
    code = """subroutine test()
    integer :: i
    do i = 1, 100
        EXIT
    end do
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(Fparser2CodeBlock)
    assert codeblocks[0].contains_exit_stmt()
    assert not codeblocks[1].contains_exit_stmt()


def test_fparser_codeblock_contains_stop_stmt(fortran_reader):
    """Test the contains_stop_stmt function works correctly for Fparser
    codeblocks."""
    code = """subroutine test()
    integer :: i
    if (i == 10) then
        STOP 3 ! Fortran2008 stop syntax.
    endif
    if (i == 4) then
        STOP
    end if
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    psyir = fortran_reader.psyir_from_source(code)
    codeblocks = psyir.walk(Fparser2CodeBlock)
    assert codeblocks[0].contains_stop_stmt()
    assert codeblocks[1].contains_stop_stmt()
    assert not codeblocks[2].contains_stop_stmt()


def test_treesitter_codeblock_contains_goto_stmt():
    """Test the contains_goto_stmt function works correctly for treesitter
    codeblocks."""
    code = """subroutine test()
    integer :: i
    GOTO 1234
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    processor = FortranTreeSitterReader()
    ptree = processor.generate_parse_tree_from_source(code)
    psyir = processor.generate_psyir(ptree)
    codeblocks = psyir.walk(TreeSitterCodeBlock)
    with pytest.raises(NotImplementedError) as excinfo:
        assert codeblocks[0].contains_goto_stmt()
        # TODO #3083: Treesitter implementation is a work in progress.
        # assert not codeblocks[1].contains_goto_stmt()
    assert "Treesitter support is incomplete." in str(excinfo.value)


def test_treesitter_codeblock_contains_cycle_stmt():
    """Test the contains_cycle_stmt function works correctly for treesitter
    codeblocks."""
    code = """subroutine test()
    integer :: i
    do i = 1, 100
        CYCLE
    end do
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    processor = FortranTreeSitterReader()
    ptree = processor.generate_parse_tree_from_source(code)
    psyir = processor.generate_psyir(ptree)
    codeblocks = psyir.walk(TreeSitterCodeBlock)
    with pytest.raises(NotImplementedError) as excinfo:
        assert codeblocks[0].contains_cycle_stmt()
        # TODO #3083: Treesitter implementation is a work in progress.
        # assert not codeblocks[1].contains_cycle_stmt()
    assert "Treesitter support is incomplete." in str(excinfo.value)


def test_treesitter_codeblock_contains_exit_stmt():
    """Test the contains_exit_stmt function works correctly for treesitter
    codeblocks."""
    code = """subroutine test()
    integer :: i
    do i = 1, 100
        CYCLE
    end do
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    processor = FortranTreeSitterReader()
    ptree = processor.generate_parse_tree_from_source(code)
    psyir = processor.generate_psyir(ptree)
    codeblocks = psyir.walk(TreeSitterCodeBlock)
    with pytest.raises(NotImplementedError) as excinfo:
        assert codeblocks[0].contains_exit_stmt()
        # TODO #3083: Treesitter implementation is a work in progress.
        # assert not codeblocks[1].contains_exit_stmt()
    assert "Treesitter support is incomplete." in str(excinfo.value)


def test_treesitter_codeblock_contains_stop_stmt(fortran_reader):
    """Test the contains_stop_stmt function works correctly for treesitter
    codeblocks."""
    code = """subroutine test()
    integer :: i
    if (i == 10) then
        STOP 3
    endif
    if (i == 4) then
        STOP
    end if
    i = 1
    write(*,*) "Hello"
    1234 i = 3
    end subroutine test"""
    processor = FortranTreeSitterReader()
    ptree = processor.generate_parse_tree_from_source(code)
    psyir = processor.generate_psyir(ptree)
    codeblocks = psyir.walk(TreeSitterCodeBlock)
    with pytest.raises(NotImplementedError) as excinfo:
        assert codeblocks[0].contains_stop_stmt()
        # TODO #3083: Treesitter implementation is a work in progress.
        # assert codeblocks[1].contains_stop_stmt()
        # assert not codeblocks[2].contains_stop_stmt()
    assert "Treesitter support is incomplete." in str(excinfo.value)
