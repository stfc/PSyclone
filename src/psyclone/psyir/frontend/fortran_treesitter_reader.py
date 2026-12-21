# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2025-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

'''Translate Fortran parse trees from Tree-sitter into PSyIR.

The `Fortran grammar
<https://github.com/stadelmanma/tree-sitter-fortran/blob/master/grammar.js>`_
defines the parse tree in its ``rules`` section. Consult the version pinned in
``pyproject.toml`` and the `Tree-sitter grammar DSL
<https://tree-sitter.github.io/tree-sitter/creating-parsers/2-the-grammar-dsl.html>`_.

To make it easy to follow the treesitter grammar just reading this implementation,
most handlers unpack ``tsnode.children`` in grammar order. Starred names collect
optional or repeated children. A leading underscore marks an unused child.
For example, the following assignment captures the signature and body of a
routine and ignores its closing statement::

    signature, *routine_body, _end_routine_statement = tsnode.children

This gives a close view of what the treesitter rule is and purposely fails if the
underlaying concepts add more children, instead of silently ignore them as some
iterative or children search based implementations would do.
'''

from __future__ import annotations

import codecs
import logging
from collections.abc import Callable, Generator, Iterable
from contextlib import contextmanager
from dataclasses import dataclass
from enum import Enum, auto
from os import PathLike
from typing import TYPE_CHECKING

from psyclone.errors import InternalError
from psyclone.psyir import nodes, symbols
from psyclone.psyir.nodes.codeblock import CodeBlock, TreeSitterCodeBlock

if TYPE_CHECKING:
    # Purposely imported inside typechecking because at runtime we want to lazily
    # import the parser only when it is actually used (import inside
    # generate_parse_tree_from_source)
    from tree_sitter import Node as TSNode

    from psyclone.psyir.symbols.interfaces import SymbolInterface

logger = logging.getLogger(__name__)


def log_decode_error_handler(err: UnicodeDecodeError) -> tuple[str, int]:
    '''A custom error handler for use when reading files. Removes any
    characters that cause decoding errors and logs the error.

    :param err: decoding error reported by the UTF-8 codec.

    :returns: an empty replacement string and the offset at which to resume.
    '''
    # Log the fact that this character will be removed from the input file
    logger.warning("Skipped bad character in input file, %s", err)
    return ("", err.end)

codecs.register_error("treesitter-encoding", log_decode_error_handler)


def to_str(node: TSNode) -> str:
    '''
    :param node: a Tree-sitter node.

    :returns: the node text decoded as UTF-8, or an empty string.
    '''
    return node.text.decode('utf8') if node.text else ""


@dataclass(frozen=True)
class _CommonDeclAttributes:
    '''Properties shared by all entities in a Fortran declaration.

    :param datatype: common PSyIR datatype or ``None`` if unsupported.
    :param intent: common PSyIR argument access.
    :param qualifiers: names of all declaration qualifiers.
    :param unsupported: qualifiers not represented directly in PSyIR.
    :param prefix: text before ``::``, used to construct a
        :py:class:`psyclone.psyir.symbols.UnsupportedFortranType`.
    '''

    datatype: symbols.DataType | symbols.DataTypeSymbol | None
    intent: symbols.ArgumentInterface.Access
    qualifiers: frozenset[str]
    unsupported: frozenset[str]
    prefix: str


class _NodeExpectation(Enum):
    '''Expected result of processing tree-sitter nodes.'''

    #: Expect a list (of zero, one or multiple) PSyIR nodes
    LIST = auto()
    #: Expect no resulting node
    NONE = auto()
    #: Expect no resulting node, NotImplemented are captured as UnsupportedTypes
    SPECS = auto()
    #: Expect exactly one node
    ONE = auto()
    #: Expect exactly one node that is a DataNode
    EXPRESSION = auto()


class FortranTreeSitterReader:
    '''Parse Fortran with Tree-sitter and translate it into PSyIR.

    The reader dispatches each parse tree node to its handler. A context
    manager tracks the current symbol table and restores the enclosing
    scope when the handler exits.

    Handlers raise ``NotImplementedError`` for valid Fortran that the reader
    cannot translate. The reader preserves this source in a
    :py:class:`psyclone.psyir.nodes.CodeBlock` or an unsupported declaration.
    Invalid Fortran can raise ``ValueError``. An unexpected parser state
    raises :py:class:`psyclone.errors.InternalError`.

    Note: This is under development, this reader supports only a subset of the
    Fortran handled by the fparser frontend and it still incurs the cost of importing
    fparser (because it's imports are not well isolated). The options
    below are accepted for compatibility and currently have no effect on
    parsing.

    :param ignore_directives: whether to ignore directives.
    :param last_comments_as_codeblocks: whether to retain trailing comments
        in a block as code blocks.
    :param resolve_modules: whether to resolve modules, or a list of module
        names to resolve.
    :param ignore_comments: whether to ignore comments.
    :param free_form: whether the source uses free-form Fortran.
    :param conditional_openmp: whether to parse conditional OpenMP statements.
    '''

    _UNARY_OPERATORS = {
        "+": nodes.UnaryOperation.Operator.PLUS,
        "-": nodes.UnaryOperation.Operator.MINUS,
        ".not.": nodes.UnaryOperation.Operator.NOT,
    }
    _BINARY_OPERATORS = {
        "+": nodes.BinaryOperation.Operator.ADD,
        "-": nodes.BinaryOperation.Operator.SUB,
        "*": nodes.BinaryOperation.Operator.MUL,
        "/": nodes.BinaryOperation.Operator.DIV,
        "**": nodes.BinaryOperation.Operator.POW,
        "==": nodes.BinaryOperation.Operator.EQ,
        ".eq.": nodes.BinaryOperation.Operator.EQ,
        "/=": nodes.BinaryOperation.Operator.NE,
        ".ne.": nodes.BinaryOperation.Operator.NE,
        "<": nodes.BinaryOperation.Operator.LT,
        ".lt.": nodes.BinaryOperation.Operator.LT,
        "<=": nodes.BinaryOperation.Operator.LE,
        ".le.": nodes.BinaryOperation.Operator.LE,
        ">": nodes.BinaryOperation.Operator.GT,
        ".gt.": nodes.BinaryOperation.Operator.GT,
        ">=": nodes.BinaryOperation.Operator.GE,
        ".ge.": nodes.BinaryOperation.Operator.GE,
        ".and.": nodes.BinaryOperation.Operator.AND,
        ".or.": nodes.BinaryOperation.Operator.OR,
        ".eqv.": nodes.BinaryOperation.Operator.EQV,
        ".neqv.": nodes.BinaryOperation.Operator.NEQV,
    }
    _INTENT_ACCESS = {
        "in": symbols.ArgumentInterface.Access.READ,
        "out": symbols.ArgumentInterface.Access.WRITE,
        "inout": symbols.ArgumentInterface.Access.READWRITE,
    }

    # Some tree-sitter node types share the same handler.
    _HANDLER_REDIRECTIONS = {
        "subroutine": "_procedure_handler",
        "function": "_procedure_handler",
        "program": "_procedure_handler",
        "unary_expression": "_operation",
        "logical_expression": "_operation",
        "relational_expression": "_operation",
        "math_expression": "_operation",
        "allocate_statement": "_memory_statement",
        "deallocate_statement": "_memory_statement",
        "nullify_statement": "_memory_statement",
    }

    # These arguments intentionally mirror the other Fortran reader API.
    # pylint: disable=too-many-arguments,too-many-positional-arguments
    def __init__(
        self,
        ignore_directives: bool = True,
        last_comments_as_codeblocks: bool = False,
        resolve_modules: bool | list[str] = False,
        ignore_comments: bool = True,
        free_form: bool = True,
        conditional_openmp: bool = True,
    ) -> None:
        # TODO #3083: Arguments are currently not used nor typechecked, but if
        # we decide this is the common reader interface, this can be done in a
        # super class instead of duplicate it here.
        self._ignore_directives = ignore_directives
        self._resolve_modules = resolve_modules
        self._last_comments_as_codeblocks = last_comments_as_codeblocks
        self._ignore_comments = ignore_comments
        self._free_form = free_form
        self._conditional_openmp = conditional_openmp
        unsupported_options = {
            "ignore_directives": not ignore_directives,
            "last_comments_as_codeblocks": last_comments_as_codeblocks,
            "resolve_modules": resolve_modules,
            "ignore_comments": not ignore_comments,
            "free_form": not free_form,
            "conditional_openmp": not conditional_openmp,
        }
        requested = [name for name, enabled in unsupported_options.items()
                     if enabled]
        if requested:
            logger.warning(
                "FortranTreeSitterReader does not implement these requested "
                "options: %s. They are ignored.", ", ".join(requested))
        # Use a disposable table until translation enters a Fortran scope.
        self._current_scope: symbols.SymbolTable = symbols.SymbolTable()

    def generate_parse_tree_from_file(
        self, file_path: str | PathLike[str]
    ) -> TSNode:
        '''Read a Fortran source file and get its treesitter parse_tree.

        :param file_path: path to the source file.

        :returns: the root of the Tree-sitter parse tree.

        :raises OSError: if the file cannot be read.
        :raises ValueError: if the parser reports a syntax error.
        '''
        with open(
            file_path, encoding="utf-8", errors="treesitter-encoding"
        ) as fortran_file:
            source_code = fortran_file.read()
        return self.generate_parse_tree_from_source(source_code)

    def generate_parse_tree_from_source(
        self, source_code: str, partial_code: str = ""
    ) -> TSNode:
        '''Parse Fortran source code using Tree-sitter.

        :param source_code: the Fortran source code to parse.
        :param partial_code: reserved for parsing fragments, currently ignored.

        :returns: the root of the Tree-sitter parse tree.

        :raises ValueError: if the parser reports a syntax error.
        '''
        # pylint: disable=unused-argument
        # Load the optional parser dependencies only when parsing source.
        # pylint: disable-next=import-outside-toplevel
        import tree_sitter_fortran

        # pylint: disable-next=import-outside-toplevel
        from tree_sitter import Language, Parser

        def report_errors(node: TSNode) -> None:
            '''Report the first syntax error in this subtree.

            :param node: the current Tree-sitter node.

            :raises ValueError: if the given node has a parsing error.
            '''
            if node.type == 'ERROR':
                raise ValueError(
                    f"Syntax Error found at line {node.start_point[0] + 1}: "
                    f"{to_str(node)}")
            for child in node.children:
                report_errors(child)

        language = Language(tree_sitter_fortran.language())
        parser = Parser(language)
        parse_tree = parser.parse(bytes(source_code, "utf8"))
        report_errors(parse_tree.root_node)
        return parse_tree.root_node

    def generate_psyir(self, parse_tree: TSNode) -> nodes.Node:
        '''Translate a Tree-sitter parse tree into PSyIR.

        :param parse_tree: root of the parse tree.

        :returns: the corresponding PSyIR node.

        :raises ValueError: if declarations conflict.
        :raises InternalError: if translation does not produce one node.
        '''
        # This is the public entry point, reset the scoping pointer
        self._current_scope = symbols.SymbolTable()
        return self._process_nodes(parse_tree, _NodeExpectation.ONE)

    @contextmanager
    def _using_scope(
        self, symtab: symbols.SymbolTable
    ) -> Generator[None, None, None]:
        '''Use the given symbol table until the context exits.

        :param symtab: symbol table for the scope being translated.

        :yields: control with ``symtab`` as the current symbol table.
        '''
        previous_scope = self._current_scope
        self._current_scope = symtab
        try:
            yield
        finally:
            self._current_scope = previous_scope

    @contextmanager
    def _using_temporary_scope(
        self, parent: nodes.ScopingNode,
        scope: nodes.ScopingNode | None = None
    ) -> Generator[None, None, None]:
        '''Temporarily attach a scope to a parent for symbol lookup. This is useful
        when the resulting PSyIR doesn't need the scope but lookups still need to
        find the parent. For example, the components of a derived type need access to
        names such as ``size`` in the enclosing module during translation.

        .. code-block:: fortran

            module m
               integer, parameter :: size = 10
               type myt
                  integer, dimension(size) :: array
               end type
            end module

        :param parent: enclosing scope used for symbol lookup.
        :param scope: existing orphan scope, or ``None`` to create one.

        :yields: control with the temporary scope active.

        :raises InternalError: if the supplied scope already has a parent.
        '''
        if scope:
            if scope.parent is not None:
                raise InternalError("The supplied scope must be an orphan")
        else:
            scope = nodes.ScopingNode(symbol_table=symbols.SymbolTable())

        previous_scope = self._current_scope
        # Intentionally bypass bidirectional link and child validation.
        # pylint: disable=protected-access
        scope._parent = parent
        self._current_scope = scope.symbol_table
        try:
            yield
        finally:
            # Remove soft link
            scope._parent = None
            self._current_scope = previous_scope

    def _process_nodes(
        self,
        tsnodes: TSNode | Iterable[TSNode],
        expect: _NodeExpectation,
    ) -> list[nodes.Node] | nodes.Node | None:
        '''Dispatch parse tree nodes to their handlers.

        Group consecutive unsupported statements into a single
        :py:class:`~psyclone.psyir.nodes.CodeBlock`. Preserve unsupported
        declarations in the current symbol table.

        :param tsnodes: one Tree-sitter node or an iterable of nodes.
        :param expect: expected number and kind of result nodes.

        :returns: PSyIR nodes produced from the supplied tree-sitter nodes.

        :raises InternalError: if the expectation is invalid.
        :raises InternalError: if the result has the wrong number of nodes.
        :raises InternalError: if an expression produces a non-data node.
        '''
        if not isinstance(expect, _NodeExpectation):
            raise InternalError(
                f"Unsupported node expectation '{expect}'")
        list_of_nodes = tsnodes if isinstance(tsnodes, Iterable) else [tsnodes]
        children = []
        pending_nodes = []
        pending_reasons = []

        def flush_codeblock():
            '''Emit the pending run of unsupported statements in order.'''
            if pending_nodes:
                children.append(self._create_codeblock(
                    pending_nodes[:], "\n- ".join(pending_reasons)))
                pending_nodes.clear()
                pending_reasons.clear()

        for tsnode in list_of_nodes:
            try:
                handler = self._get_handler(tsnode)
                result = handler(tsnode)
                # A successful translation ends any run of unsupported nodes.
                flush_codeblock()
                if result is not None:
                    children.append(result)
            except NotImplementedError as err:
                if expect is _NodeExpectation.SPECS:
                    # If it reaches this point it means we haven't even
                    # identified its name, but to not lose the statement
                    # we still add it in the symtab as an UnsupportedType
                    symbol = self._current_scope.new_symbol(
                        root_name="PSYCLONE_UNSUPPORTED",
                        symbol_type=symbols.DataSymbol,
                        datatype=symbols.UnsupportedFortranType(to_str(tsnode))
                    )
                    # TODO #3083: We need to hardcode the type_text
                    symbol.datatype._type_text = to_str(tsnode)
                else:
                    # Only statement lists may combine separate source nodes.
                    if expect is _NodeExpectation.LIST:
                        pending_nodes.append(tsnode)
                        if str(err) not in pending_reasons:
                            pending_reasons.append(str(err))
                        continue
                    structure = (CodeBlock.Structure.EXPRESSION
                                 if expect is _NodeExpectation.EXPRESSION
                                 else CodeBlock.Structure.STATEMENT)
                    children.append(
                        self._create_codeblock(tsnode, str(err), structure))

        flush_codeblock()

        # Validate that the parsed nodes match the expectations of the caller
        if expect in (_NodeExpectation.ONE, _NodeExpectation.EXPRESSION):
            if len(children) != 1:
                raise InternalError(
                    f"Only one node was expected in this location but got:\n"
                    f"{[type(c).__name__ for c in children]}"
                )
            if expect is _NodeExpectation.EXPRESSION:
                if not isinstance(children[0], nodes.DataNode):
                    raise InternalError(
                        f"A DataNode was expected in this location but got: "
                        f"{type(children[0]).__name__}"
                    )
            return children[0]
        if expect in (_NodeExpectation.NONE, _NodeExpectation.SPECS):
            if len(children) != 0:
                raise InternalError(
                    f"No node was expected in this location but got:\n"
                    f"{[type(c).__name__ for c in children]}"
                )
            return None
        return children

    @staticmethod
    def _create_codeblock(
        tsnode: TSNode | list[TSNode], reason: str,
        structure: CodeBlock.Structure = CodeBlock.Structure.STATEMENT
    ) -> TreeSitterCodeBlock:
        '''Preserve valid Fortran that the reader cannot translate.

        :param tsnode: tree-sitter node or list of consecutive unsupported
            nodes.
        :param reason: human-readable explanation of the limitation.
        :param structure: whether the unsupported code is a statement or an
            expression.

        :returns: a code block containing the original parse tree nodes.
        '''
        code_block = TreeSitterCodeBlock(tsnode, structure)
        code_block.append_preceding_comment(
            f"PSyclone CodeBlock (unsupported code) reason:\n"
            f"- {reason}"
        )
        return code_block

    def _get_handler(self, tsnode: TSNode) -> Callable:
        '''
        :param tsnode: a Tree-sitter node.

        :returns: the method that handles the given node type.

        :raises NotImplementedError: if the given node type does not have a
            handler for it.
        '''
        # Some nodes use a common handler
        redirection = self._HANDLER_REDIRECTIONS.get(tsnode.type)
        if redirection:
            return getattr(self, redirection)

        # Otherwise use the handler that matches its name
        handler = getattr(self, f"_{tsnode.type}_handler", None)
        if handler is not None:
            return handler

        # If at this point we still don't have a handler, it is unsupported
        raise NotImplementedError(
            f"Unsupported '{tsnode.type}' tree-sitter node.")

    def _translation_unit_handler(
        self, tsnode: TSNode
    ) -> nodes.FileContainer:
        '''Translate a Fortran translation unit.

        :param tsnode: root of the Tree-sitter parse tree.

        :returns: a FileContainer holding the translated program units.
        '''
        file_container = nodes.FileContainer("")
        with self._using_scope(file_container.symbol_table):
            file_container.children.extend(
                self._process_nodes(tsnode.children, _NodeExpectation.LIST)
            )
        return file_container

    def _module_handler(
        self, tsnode: TSNode
    ) -> nodes.Container:
        '''Translate a Fortran module and its contained procedures.

        :param tsnode: module node in the parse tree.

        :returns: a Container representing the module.

        :raises NotImplementedError: for unsupported module access rules.
        '''
        (module_statement, *specifications,
         _end_module_statement) = tsnode.children
        _module_keyword, name = module_statement.children
        container = nodes.Container(to_str(name))

        internal = None
        for index, child in enumerate(specifications):
            if child.type == "internal_procedures":
                internal = specifications.pop(index)
                break

        with self._using_scope(container.symbol_table):
            visibility_map = self._process_access_statements(specifications)

            # Implicit statement is currently ignored and the access statements
            # are already handled above
            skip = {
                "implicit_statement", "public_statement", "private_statement"
            }
            # Parse the specification part
            self._process_nodes(
                [child for child in specifications
                 if child.type not in skip], _NodeExpectation.SPECS)

            # Parse the execution part
            if internal:
                self._predeclare_routines(internal.children)
                container.children.extend(
                    self._process_nodes(
                        [child for child in internal.children
                         if child.type != "contains_statement"],
                        _NodeExpectation.LIST))
            self._apply_visibility(visibility_map)
        return container

    def _procedure_handler(
        self, tsnode: TSNode
    ) -> nodes.Routine:
        '''Translate a main program, subroutine or function.

        :param tsnode: program unit in the parse tree.

        :returns: the translated Routine.

        :raises NotImplementedError: if the PROGRAM statement is missing.
        :raises NotImplementedError: for an unsupported function result type.
        :raises NotImplementedError: if an implicit declaration cannot be kept.
        :raises InternalError: if there is no enclosing PSyIR scope.
        '''
        # This handler is used by multiple nodes in _HANDLER_REDIRECTIONS,
        # currently: "subroutine", "function" and "program". Get the exact
        # node type
        routine_kind = tsnode.type
        if (routine_kind == "program" and
                tsnode.children[0].type != "program_statement"):
            raise NotImplementedError(
                "Main programs without a PROGRAM statement are not supported")
        signature, *routine_body, _end_routine_statement = tsnode.children
        signature_children = {}
        for child in signature.children:
            signature_children.setdefault(child.type, []).append(child)
        name_node, = signature_children["name"]
        name = to_str(name_node)
        parameter_nodes = signature_children.get("parameters", [])
        parameters = parameter_nodes[0] if parameter_nodes else None
        argument_names = tuple(
            to_str(child) for child in parameters.children
            if child.type == "identifier") if parameters else ()
        return_name, return_type = self._function_return_info(
            signature, name, routine_kind)

        # Insert arguments before declarations so specify_argument_list() can
        # retain source order. Declarations later complete these placeholders.
        routine_table = symbols.SymbolTable()
        for arg_name in argument_names:
            routine_table.add(symbols.DataSymbol(
                arg_name, symbols.UnresolvedType(),
                interface=symbols.ArgumentInterface()))
        if return_name and return_name not in routine_table:
            routine_table.add(symbols.DataSymbol(
                return_name, return_type or symbols.UnresolvedType()))

        rsymbol = self._create_routine_symbol(
            name, signature, return_type)
        qualifiers = {
            to_str(child).lower().replace("-", "_")
            for child in signature_children.get("procedure_qualifier", [])}
        is_recursive = (True if "recursive" in qualifiers else
                        False if "non_recursive" in qualifiers else None)
        routine = nodes.Routine(
            rsymbol, is_program=routine_kind == "program",
            is_recursive=is_recursive,
            symbol_table=routine_table)

        # A routine must be parsed inside a scope as it is also a declaration
        parent_symtab = self._current_scope
        parent = parent_symtab.node if parent_symtab else None
        if not isinstance(parent, nodes.ScopingNode):
            raise InternalError(
                "A Routine must be translated within a PSyIR scope")

        with self._using_temporary_scope(parent, routine):
            vis_map = self._process_access_statements(routine_body)
            # Implicit statements are currently ignored.
            skip = {"implicit_statement"}
            routine.children.extend(self._process_nodes(
                [child for child in routine_body
                 if child.type not in skip], _NodeExpectation.LIST))

            args = [routine.symbol_table.lookup(name)
                    for name in argument_names]
            routine.symbol_table.specify_argument_list(args)
            if return_name:
                routine.return_symbol = routine.symbol_table.lookup(
                    return_name)
            self._apply_visibility(vis_map)

            # PSyIR cannot represent implicitly declared data. Leave
            # unresolved names alone only when a wildcard import or a
            # CodeBlock could contain their declaration, matching the
            # conditions under which the Fortran backend can preserve them.
            fallback_context = (
                routine.symbol_table.wildcard_imports() or
                routine.walk(nodes.CodeBlock))
            for symbol in routine.symbol_table.datasymbols:
                if not isinstance(symbol.datatype, symbols.UnresolvedType):
                    continue
                if (isinstance(symbol.interface,
                               symbols.UnresolvedInterface) and
                        fallback_context):
                    continue
                raise NotImplementedError(
                    f"Implicit declaration of '{symbol.name}' is not "
                    f"supported")
        return routine

    def _function_return_info(
        self, signature: TSNode, routine_name: str, routine_kind: str
    ) -> tuple[str | None, symbols.DataType | symbols.DataTypeSymbol | None]:
        '''Extract result name and datatype from a function statement.

        :param signature: node containing the function signature.
        :param routine_name: name of the program unit.
        :param routine_kind: one of ``program``, ``subroutine`` or
            ``function``.

        :returns: result-symbol name and datatype, both ``None`` for a
            non-function.

        :raises NotImplementedError: if the result type is unsupported.
        '''
        if routine_kind != "function":
            return None, None

        signature_children = {}
        for child in signature.children:
            signature_children.setdefault(child.type, []).append(child)
        result_nodes = signature_children.get("function_result", [])
        result = result_nodes[0] if result_nodes else None
        result_name_nodes = ([child for child in result.children
                              if child.type == "identifier"]
                             if result else [])
        result_name = (result_name_nodes[0] if result_name_nodes else None)
        return_name = to_str(result_name) if result_name else routine_name
        type_nodes = (signature_children.get("intrinsic_type", []) +
                      signature_children.get("derived_type", []))
        type_node = type_nodes[0] if type_nodes else None
        if not type_node:
            # The function signature may not have a datatype declared in the
            # signature itself. It may be declared later in its declarations
            return return_name, None
        try:
            return return_name, self._datatype_from_type(type_node)
        except (NotImplementedError, KeyError, TypeError) as err:
            # UnsupportedFortranType must contain a valid entity declaration.
            # A function prefix is not one, so retaining it on the result
            # symbol makes the backend fail. Preserve the complete procedure
            # as a CodeBlock instead.
            raise NotImplementedError(
                "Function return type is not supported") from err

    def _predeclare_routines(self, tsnodes: Iterable[TSNode]) -> None:
        '''Create symbols for contained procedures before translating bodies.

        This makes calls in an earlier procedure resolve to the same symbol as
        a procedure whose implementation occurs later in the source.

        :param tsnodes: children of an internal-procedures node.
        '''
        symtab = self._current_scope
        for procedure in tsnodes:
            if procedure.type not in ("subroutine", "function"):
                continue
            signature, *_body, _end_statement = procedure.children
            name_node, = [child for child in signature.children
                          if child.type == "name"]
            name = to_str(name_node)
            try:
                return_info = self._function_return_info(
                    signature, name, procedure.type)
                return_type = return_info[1]
            except NotImplementedError:
                # Still establish identity for calls. Translation of the
                # procedure itself will subsequently preserve its source.
                return_type = None
            routine_symbol = self._create_routine_symbol(
                name, signature, return_type)
            if name not in symtab:
                symtab.add(routine_symbol)

    def _create_routine_symbol(
        self, name: str, signature: TSNode,
        return_type: symbols.DataType | symbols.DataTypeSymbol | None
    ) -> symbols.RoutineSymbol:
        '''Create or complete the symbol for a program unit.

        An interface block may create the symbol before its implementation is
        visited. Reusing it ensures interface members and the routine
        refer to the same object.

        :param name: routine name.
        :param signature: the signature node of the routine.
        :param return_type: translated function return type, if any.

        :returns: the RoutineSymbol for the program unit.
        '''
        qualifiers = {
            to_str(child).lower().replace("-", "_")
            for child in signature.children
            if child.type == "procedure_qualifier"}
        is_elemental = "elemental" in qualifiers
        is_pure = ("pure" in qualifiers or
                   (is_elemental and "impure" not in qualifiers))
        visibility = self._current_scope.default_visibility
        try:
            routine_symbol = self._current_scope.lookup(name)
        except KeyError:
            routine_symbol = None
        if isinstance(routine_symbol, symbols.RoutineSymbol):
            routine_symbol.datatype = (
                return_type or routine_symbol.datatype)
            routine_symbol.is_pure = is_pure
            routine_symbol.is_elemental = is_elemental
            routine_symbol.visibility = visibility
            return routine_symbol
        return symbols.RoutineSymbol(
            name, datatype=return_type or symbols.UnresolvedType(),
            is_pure=is_pure,
            is_elemental=is_elemental,
            visibility=visibility)

    def _number_literal_handler(
        self, tsnode: TSNode
    ) -> nodes.Literal:
        '''Translate an integer or real literal.

        :param tsnode: number-literal tree-sitter node.

        :returns: a numeric Literal.
        '''
        text = to_str(tsnode).lower()
        value, kind_separator, kind = text.partition("_")
        if not kind_separator:
            kind = None
        is_real = any(char in value for char in ".ed")
        # PSyIR stores all real exponents using ``e`` notation while the
        # Fortran ``d`` exponent also specifies double precision.
        has_double_exponent = "d" in value
        if has_double_exponent:
            value = value.replace("d", "e", 1)
        datatype = (
            symbols.ScalarType.real_double_type()
            if has_double_exponent else
            symbols.ScalarType.real_type()
            if is_real else symbols.ScalarType.integer_type())
        if kind:
            # A numeric Fortran KIND value is processor-specific and is not
            # equivalent to either a byte size or PSyIR relative precision.
            precision = (int(kind) if kind.isdigit()
                         else nodes.Reference(self._kind_symbol(kind)))
            datatype = symbols.ScalarType(
                datatype.intrinsic, precision)
        return nodes.Literal(value, datatype)

    def _string_literal_handler(
        self, tsnode: TSNode
    ) -> nodes.Literal:
        '''Translate a character literal.

        :param tsnode: string-literal tree-sitter node.

        :returns: a character Literal.
        '''
        text = to_str(tsnode)
        quote_position = min(position for position in
                             (text.find("'"), text.find('"'))
                             if position >= 0)
        quote = text[quote_position]

        prefix = text[:quote_position]
        datatype = symbols.ScalarType.character_type()
        if prefix:
            kind = prefix[:-1].lower()
            precision = (int(kind) if kind.isdigit() else
                         nodes.Reference(self._kind_symbol(kind)))
            datatype = symbols.ScalarType(
                symbols.ScalarType.Intrinsic.CHARACTER, precision)
        value = text[quote_position + 1:-1].replace(quote * 2, quote)
        return nodes.Literal(value, datatype)

    def _boolean_literal_handler(
        self, tsnode: TSNode
    ) -> nodes.Literal:
        '''Translate a logical literal.

        :param tsnode: boolean-literal tree-sitter node.

        :returns: a logical Literal.
        '''
        value = to_str(tsnode).lower().strip(".")
        return nodes.Literal(value, symbols.ScalarType.boolean_type())

    def _variable_declaration_handler(
        self, tsnode: TSNode
    ) -> None:
        '''Translate every entity in a variable declaration.

        :param tsnode: variable-declaration tree-sitter node.
        '''
        # A declaration has properties shared by every entity (type and
        # attributes) followed by one or more entity-specific declarators.
        type_nodes = [child for child in tsnode.children
                      if child.type in ("intrinsic_type", "derived_type")]
        type_node, = type_nodes

        qualifiers = [child for child in tsnode.children
                      if child.type == "type_qualifier"]
        qualifier_names = frozenset(
            child.children[0].type
            for child in qualifiers if child.children)
        supported_qualifiers = {
            "allocatable", "dimension", "intent", "parameter", "private",
            "public", "save"
        }
        # If we find anything else it will be UnsupportedType
        unsupported = qualifier_names.difference(supported_qualifiers)
        try:
            datatype = self._datatype_from_type(type_node)
        except (NotImplementedError, KeyError, TypeError):
            datatype = None

        dimension = None
        for qualifier in qualifiers:
            if (qualifier.children and
                    qualifier.children[0].type == "dimension"):
                dimension_nodes = [child for child in qualifier.children
                                   if child.type == "argument_list"]
                if dimension_nodes:
                    dimension, = dimension_nodes
                break
        is_allocatable = "allocatable" in qualifier_names
        if datatype and dimension:
            try:
                shape = self._shape_from_node(dimension, is_allocatable)
                datatype = symbols.ArrayType(datatype, shape)
            except (NotImplementedError, TypeError):
                datatype = None

        intent_nodes = [item for item in qualifiers
                        if (item.children and
                            item.children[0].type == "intent")]
        intent_node = intent_nodes[0] if intent_nodes else None
        intent = symbols.ArgumentInterface.Access.UNKNOWN
        if intent_node:
            access_nodes = [child for child in intent_node.children
                            if child.type in self._INTENT_ACCESS]
            if access_nodes:
                access_node, = access_nodes
                intent = self._INTENT_ACCESS[access_node.type]
        common_attr = _CommonDeclAttributes(
            datatype, intent, qualifier_names,
            frozenset(unsupported),
            to_str(tsnode).split("::", maxsplit=1)[0].strip())

        for declarator in tsnode.children:
            if declarator.type in (
                    "identifier", "sized_declarator", "init_declarator"):
                self._declare_entity(declarator, common_attr)

    def _declare_entity(
        self, declarator: TSNode, common_attr: _CommonDeclAttributes
    ) -> None:
        '''Translate one entity and add it to the current symbol table.

        :param declarator: identifier or entity-declarator tree-sitter node.
        :param common_attr: properties shared by the complete declaration.
        '''
        identifier_nodes = ([declarator]
                            if declarator.type == "identifier" else
                            [child for child in declarator.children
                             if child.type == "identifier"])
        id_node = identifier_nodes[0] if identifier_nodes else None
        name = to_str(id_node)
        datatype, initial_value = self._declarator_datatype(
            declarator, common_attr)

        visibility = self._current_scope.default_visibility
        if "public" in common_attr.qualifiers:
            visibility = symbols.Symbol.Visibility.PUBLIC
        elif "private" in common_attr.qualifiers:
            visibility = symbols.Symbol.Visibility.PRIVATE

        kwargs = {"visibility": visibility}
        interface = self._declaration_interface(
            name, common_attr, initial_value is not None)
        if interface is not None:
            kwargs["interface"] = interface
        if initial_value is not None:
            kwargs["initial_value"] = initial_value
        if "parameter" in common_attr.qualifiers:
            kwargs["is_constant"] = True
        declared_symbol = symbols.DataSymbol(name, datatype, **kwargs)
        self._add_or_update_datasymbol(declared_symbol)

    def _declarator_datatype(
        self, declarator: TSNode, common_attr: _CommonDeclAttributes
    ) -> tuple[
        symbols.DataType | symbols.DataTypeSymbol, nodes.DataNode | None
    ]:
        '''Translate one entity's datatype and initial value.

        Entity-specific syntax must be handled independently. In particular,
        an unsupported initializer on one entity must not make its siblings
        unsupported.

        :param declarator: entity-declarator tree-sitter node.
        :param common_attr: properties shared by the complete declaration.

        :returns: entity datatype and optional initial-value expression.
        '''
        is_unsupported = bool(common_attr.unsupported)
        initial_value = None
        if declarator.type == "init_declarator":
            expressions = [
                child for child in declarator.children
                if child.type not in ("identifier", "=")]
            if expressions:
                try:
                    initial_value = self._process_nodes(
                        expressions[-1], _NodeExpectation.EXPRESSION)
                except NotImplementedError:
                    is_unsupported = True

        # An entity-specific shape takes precedence over a shared DIMENSION
        # attribute. The latter has already been translated into an ArrayType,
        # from which the elemental type can be recovered.
        datatype = common_attr.datatype
        shape_nodes = [child for child in declarator.children
                       if child.type == "size"]
        shape_node = shape_nodes[0] if shape_nodes else None
        is_allocatable = "allocatable" in common_attr.qualifiers
        if datatype and shape_node:
            try:
                elemental_type = (
                    datatype.elemental_type
                    if isinstance(datatype, symbols.ArrayType) else datatype)
                if isinstance(elemental_type, symbols.DataType):
                    elemental_type = elemental_type.copy()
                shape = self._shape_from_node(
                    shape_node, is_allocatable)
                datatype = symbols.ArrayType(elemental_type, shape)
            except (NotImplementedError, TypeError):
                datatype = None
        elif is_allocatable and not isinstance(datatype, symbols.ArrayType):
            datatype = None
        elif isinstance(datatype, symbols.DataType):
            # A datatype can contain PSyIR expressions (e.g. array bounds or
            # character length), which must not be shared between symbols.
            datatype = datatype.copy()

        # UnsupportedFortranType is preferable to losing a declaration.
        # Keep only this entity in the saved text to avoid duplicating sibling
        # names when the Fortran backend emits the symbols.
        if datatype is None or is_unsupported:
            entity = to_str(declarator).strip()
            datatype = symbols.UnsupportedFortranType(
                f"{common_attr.prefix} :: {entity}")
        return datatype, initial_value

    def _declaration_interface(
        self, name: str, common_attr: _CommonDeclAttributes,
        has_initial_value: bool = False
    ) -> SymbolInterface | None:
        '''Return the PSyIR interface for one declared entity.

        Interfaces describe where a symbol is defined and how a dummy argument
        may be accessed. They are independent of its datatype.

        :param name: declared entity name.
        :param common_attr: properties shared by the complete declaration.
        :param has_initial_value: whether the entity has an initializer.

        :returns: symbol interface, or ``None`` for an automatic local.
        '''
        symtab = self._current_scope
        if name in symtab and symtab.lookup(name).is_argument:
            return symbols.ArgumentInterface(common_attr.intent)
        if (has_initial_value or
                {"save", "parameter"}.intersection(common_attr.qualifiers)):
            return symbols.StaticInterface()
        if isinstance(symtab.node, nodes.Container):
            return symbols.DefaultModuleInterface()
        return None

    def _add_or_update_datasymbol(
        self, declared_symbol: symbols.DataSymbol
    ) -> None:
        '''Add a declared symbol or complete a dummy-argument placeholder.

        Routine arguments are inserted before declarations are processed so
        their source order is known. Their later declaration therefore updates
        the placeholder, while ordinary local declarations create a new
        :py:class:`psyclone.psyir.symbols.DataSymbol`.

        :param declared_symbol: fully translated symbol for the entity.

        :raises ValueError: if the name is already used for an imported
            module.
        :raises NotImplementedError: if an existing symbol is not a
            data symbol.
        '''
        symtab = self._current_scope
        if declared_symbol.name in symtab:
            symbol = symtab.lookup(declared_symbol.name)
            if isinstance(symbol, symbols.ContainerSymbol):
                raise ValueError(
                    f"USE module '{symbol.name}' conflicts with another "
                    f"symbol")
            if not isinstance(symbol, symbols.DataSymbol):
                raise NotImplementedError(
                    f"'{declared_symbol.name}' is already declared as a "
                    f"non-data symbol")
            symbol.datatype = declared_symbol.datatype
            symbol.visibility = declared_symbol.visibility
            if not isinstance(
                    declared_symbol.interface, symbols.AutomaticInterface):
                symbol.interface = declared_symbol.interface
            if declared_symbol.initial_value is not None:
                # The initial value belongs to the temporary symbol created
                # for this declaration. Give the existing symbol its own
                # expression tree when completing a forward reference.
                symbol.initial_value = declared_symbol.initial_value.copy()
            if declared_symbol.is_constant:
                symbol.is_constant = True
            return
        symtab.add(declared_symbol)

    def _datatype_from_type(
        self, tsnode: TSNode
    ) -> symbols.ScalarType | symbols.DataTypeSymbol:
        '''Return a PSyIR datatype for a tree-sitter type specification.

        :param tsnode: intrinsic- or derived-type tree-sitter node.

        :returns: translated PSyIR datatype.

        :raises NotImplementedError: for polymorphic declarations.
        :raises NotImplementedError: if the intrinsic type is unsupported.
        :raises NotImplementedError: if the kind expression is unsupported.
        '''
        symtab = self._current_scope
        if tsnode.type == "derived_type":
            keyword_node, _open, name_node, _close = tsnode.children
            keyword = keyword_node.type
            name = to_str(name_node)
            if keyword == "class":
                raise NotImplementedError(
                    "Polymorphic CLASS declarations are not supported")
            try:
                return self._current_scope.lookup(name)
            except KeyError:
                datatype = symbols.DataTypeSymbol(
                    name, symbols.UnresolvedType())
                symtab.add(datatype)
                return datatype

        intrinsic_node, *_kind = tsnode.children
        intrinsic = intrinsic_node.type
        mapping = {
            "integer": symbols.ScalarType.Intrinsic.INTEGER,
            "real": symbols.ScalarType.Intrinsic.REAL,
            "logical": symbols.ScalarType.Intrinsic.BOOLEAN,
            "character": symbols.ScalarType.Intrinsic.CHARACTER,
        }
        if intrinsic not in mapping:
            if to_str(tsnode).lower().replace(" ", "_") == "double_precision":
                return symbols.ScalarType.real_double_type()
            raise NotImplementedError(
                f"Intrinsic type '{intrinsic}' has no PSyIR representation")
        precision = symbols.ScalarType.Precision.UNDEFINED
        length = None
        kind_nodes = [child for child in tsnode.children
                      if child.type == "kind"]
        kind_node = kind_nodes[0] if kind_nodes else None
        if kind_node:
            values = [child for child in kind_node.children
                      if child.type not in ("(", ")", ",")]
            for value in values:
                if value.type == "keyword_argument":
                    key_node, _equals, value_node = value.children
                    key = to_str(key_node).lower()
                    if key == "len":
                        length = self._process_nodes(
                            value_node, _NodeExpectation.EXPRESSION)
                    else:
                        precision = self._precision(value_node)
                elif intrinsic == "character":
                    length = self._process_nodes(
                        value, _NodeExpectation.EXPRESSION)
                else:
                    precision = self._precision(value)
        return symbols.ScalarType(mapping[intrinsic], precision, length)

    def _precision(
        self, tsnode: TSNode
    ) -> nodes.Literal | nodes.Reference:
        '''Translate a kind expression into a scalar precision.

        :param tsnode: tree-sitter node containing the kind expression.

        :returns: an integer literal or a reference to the kind parameter.

        :raises NotImplementedError: if the kind expression is unsupported.
        '''
        expr = self._process_nodes(tsnode, _NodeExpectation.EXPRESSION)
        if isinstance(expr, nodes.Literal) and expr.value.isdigit():
            # Keep numeric KIND selectors as PSyIR expressions. An integer
            # precision would instead mean a byte size to PSyIR backends.
            return expr
        if isinstance(expr, nodes.Reference):
            # pylint: disable=unidiomatic-typecheck
            if type(expr.symbol) is symbols.Symbol:
                # All precisions must be integers
                expr.symbol.specialise(
                    symbols.DataSymbol,
                    datatype=symbols.ScalarType.integer_type())
            return expr
        raise NotImplementedError("kind expressions are not supported")

    def _kind_symbol(
        self, name: str
    ) -> symbols.Symbol:
        '''Look up or create a symbol used as a kind parameter.

        :param name: name of the kind parameter.

        :returns: the existing symbol or a new integer data symbol representing
            a kind.
        '''
        symtab = self._current_scope
        try:
            symbol = self._current_scope.lookup(name)
        except KeyError:
            symbol = symbols.DataSymbol(
                name, symbols.ScalarType.integer_type(),
                interface=symbols.UnresolvedInterface())
            symtab.add(symbol)
        return symbol

    @staticmethod
    def _split_extent(
        tsnode: TSNode
    ) -> tuple[list[TSNode], list[TSNode], bool]:
        '''Split the children of a ``lower:upper``-style construct.

        :param tsnode: tree-sitter node containing an optional colon.

        :returns: children before the colon, children after it, and whether a
            colon was present.
        '''
        colon = None
        for index, child in enumerate(tsnode.children):
            if child.type == ":":
                colon = index
                break
        if colon is None:
            return list(tsnode.children), [], False
        return (list(tsnode.children[:colon]),
                list(tsnode.children[colon + 1:]), True)

    def _shape_from_node(
        self, tsnode: TSNode, is_allocatable: bool = False
    ) -> list[
        nodes.DataNode | symbols.ArrayType.Extent |
        tuple[nodes.DataNode, nodes.DataNode | symbols.ArrayType.Extent]
    ]:
        '''Translate a declaration size or argument list into an array
        shape.

        :param tsnode: size or argument-list tree-sitter node.
        :param is_allocatable: whether open bounds are deferred rather than
            assumed shape.

        :returns: shape entries for an array declaration.

        :raises InternalError: if an extent specifier lacks a colon.
        :raises NotImplementedError: if a deferred bound has an explicit
            lower bound.
        '''
        result = []
        for child in tsnode.children:
            if child.type in ("(", ")", ","):
                continue
            if child.type == "extent_specifier":
                before, after, colon_present = self._split_extent(child)
                if not colon_present:
                    raise InternalError(
                        "An extent-specifier must contain a colon")
                if not before and not after:
                    result.append(symbols.ArrayType.Extent.DEFERRED
                                  if is_allocatable else
                                  symbols.ArrayType.Extent.ATTRIBUTE)
                elif before and not after:
                    if is_allocatable:
                        # PSyIR cannot currently distinguish a deferred upper
                        # bound with an explicit lower bound from an assumed-
                        # shape bound, so preserve the declaration verbatim.
                        raise NotImplementedError(
                            "An allocatable bound with an explicit lower "
                            "bound is not supported")
                    result.append(
                        (self._process_nodes(
                            before[0], _NodeExpectation.EXPRESSION),
                         symbols.ArrayType.Extent.ATTRIBUTE))
                elif after and not before:
                    result.append(self._process_nodes(
                        after[0], _NodeExpectation.EXPRESSION))
                else:
                    result.append((self._process_nodes(
                        before[0], _NodeExpectation.EXPRESSION),
                        self._process_nodes(
                            after[0], _NodeExpectation.EXPRESSION)))
            else:
                result.append(self._process_nodes(
                    child, _NodeExpectation.EXPRESSION))
        return result

    def _process_access_statements(
        self, tsnodes: Iterable[TSNode]
    ) -> dict[str, symbols.Symbol.Visibility]:
        '''Record default and name-specific visibility for a scope.

        :param tsnodes: tree-sitter children of the current scope.

        :returns: explicit visibility indexed by normalised symbol name.

        :raises NotImplementedError: for operator or assignment access rules.
        '''
        symtab = self._current_scope
        visibility_map = {}
        for tsnode in tsnodes:
            if tsnode.type not in ("public_statement", "private_statement"):
                continue
            # Access rules for defined operators and assignment cannot be
            # represented in a SymbolTable. Reject the containing scope so
            # that it is preserved verbatim as a CodeBlock. Module handlers
            # otherwise skip access statements after this pre-processing
            # pass, so relying on the statement handler alone would silently
            # discard these forms.
            self._public_statement_handler(tsnode)
            visibility = (symbols.Symbol.Visibility.PUBLIC
                          if tsnode.type == "public_statement" else
                          symbols.Symbol.Visibility.PRIVATE)
            names = [to_str(child) for child in tsnode.children
                     if child.type in ("identifier", "name", "type_name",
                                       "method_name")]
            if names:
                visibility_map.update({name.lower(): visibility
                                       for name in names})
            elif not any(child.type == "::" for child in tsnode.children):
                symtab.default_visibility = visibility
        return visibility_map

    def _public_statement_handler(self, tsnode: TSNode) -> None:
        '''Check whether PSyIR can represent a PUBLIC statement.

        :param tsnode: access statement in the parse tree.

        :raises NotImplementedError: for operator or assignment access rules.
        '''
        if any(child.type in ("operator", "assignment")
               for child in tsnode.children):
            raise NotImplementedError(
                "Named operator and assignment access rules are not "
                "supported")

    def _private_statement_handler(self, tsnode: TSNode) -> None:
        '''Check whether PSyIR can represent a PRIVATE statement.

        :param tsnode: access statement in the parse tree.

        :raises NotImplementedError: for operator or assignment access rules.
        '''
        self._public_statement_handler(tsnode)

    def _apply_visibility(
        self, visibility_map: dict[str, symbols.Symbol.Visibility]
    ) -> None:
        '''Apply name-specific access rules after a scope is populated.

        Fortran access statements apply irrespective of source order. Delaying
        this step until all declarations and contained routines have been
        processed means the map remains local to its scope handler.

        :param visibility_map: explicit visibility indexed by symbol name.
        '''
        symtab = self._current_scope
        for name, visibility in visibility_map.items():
            # An unsupported specification may survive only as a CodeBlock and
            # therefore have no symbol to update.
            if name in symtab:
                symtab.lookup(
                    name, scope_limit=symtab.node).visibility = visibility

    def _use_statement_handler(
        self, tsnode: TSNode
    ) -> None:
        '''Translate a USE statement into container and imported symbols.

        :param tsnode: use-statement tree-sitter node.

        :raises ValueError: if the module name conflicts with an
            existing non-container symbol.
        :raises InternalError: if the first child is not a USE keyword.
        '''
        symtab = self._current_scope
        use_keyword, *use_items = tsnode.children
        if use_keyword.type != "use":
            raise InternalError(
                f"Unexpected 'use_statement' tree-sitter children: "
                f"{[child.type for child in tsnode.children]}")
        module_nodes = [child for child in use_items
                        if child.type == "module_name"]
        module_node = module_nodes[0] if module_nodes else None
        module_name = to_str(module_node)
        intrinsic = any(child.type == "intrinsic" for child in use_items)
        included_nodes = [child for child in use_items
                          if child.type == "included_items"]
        included = included_nodes[0] if included_nodes else None
        wildcard = included is None
        try:
            container = symtab.lookup(module_name)
        except KeyError:
            container = symbols.ContainerSymbol(
                module_name, wildcard_import=wildcard,
                is_intrinsic=intrinsic,
                visibility=symtab.default_visibility)
            symtab.add(container)
        if not isinstance(container, symbols.ContainerSymbol):
            raise ValueError(
                f"USE module '{module_name}' conflicts with another symbol")
        # Multiple USE statements for the same module are cumulative. An
        # ONLY list must therefore not undo a wildcard import seen earlier.
        container.wildcard_import = container.wildcard_import or wildcard

        import_items = list(included.children) if included else []
        # A rename list without ONLY is represented directly beneath the USE
        # statement rather than inside ``included_items``.
        import_items.extend(
            child for child in use_items
            if child.type in ("rename", "use_rename", "use_alias"))
        for child in import_items:
            if child.type == "identifier":
                local_name = to_str(child)
                self._add_imported_symbol(
                    local_name, local_name, container)
            elif child.type in ("rename", "use_rename", "use_alias"):
                names = [item for item in child.children
                         if item.type in
                         ("identifier", "name", "local_name")]
                if len(names) == 2:
                    self._add_imported_symbol(
                        to_str(names[0]), to_str(names[1]), container)

    def _add_imported_symbol(
        self, local_name: str, remote_name: str,
        container: symbols.ContainerSymbol
    ) -> None:
        '''Add one symbol imported from a container.

        :param local_name: name used for the symbol in this scope.
        :param remote_name: original name in the imported container.
        :param container: symbol representing the imported module.
        '''
        symtab = self._current_scope
        interface = symbols.ImportInterface(
            container, orig_name=(remote_name
                                  if remote_name != local_name else None))
        try:
            existing = symtab.lookup(local_name)
        except KeyError:
            symtab.add(symbols.Symbol(
                local_name, visibility=symtab.default_visibility,
                interface=interface))
        else:
            if existing is not container:
                existing.interface = interface

    def _derived_type_definition_handler(
        self, tsnode: TSNode
    ) -> None:
        '''Translate a simple Fortran derived-type definition.

        :param tsnode: derived-type-definition tree-sitter node.

        :raises ValueError: if the type name conflicts with an
            existing non-datatype symbol.
        :raises InternalError: if the closing END TYPE statement is missing.
        :raises InternalError: if there is no enclosing PSyIR scope.
        '''
        symtab = self._current_scope
        statement, *components, end_type_statement = tsnode.children
        if end_type_statement.type != "end_type_statement":
            raise InternalError(
                f"Unexpected 'derived_type_definition' tree-sitter children: "
                f"{[child.type for child in tsnode.children]}")
        name_node, = [child for child in statement.children
                      if child.type == "type_name"]
        name = to_str(name_node)
        unsupported = (
            any(child.type == "derived_type_procedures" for child in
                components) or
            any(child.type in ("base_type_specifier", "language_binding")
                for child in statement.children) or
            any(child.type == "sequence_statement" for child in components))
        datatype = None
        if not unsupported:
            parent = symtab.node
            if not isinstance(parent, nodes.ScopingNode):
                raise InternalError(
                    "A derived type must be translated within a PSyIR scope")
            with self._using_temporary_scope(parent):
                visibility_map = self._process_access_statements(
                    components)
                try:
                    for declaration in components:
                        if declaration.type != "variable_declaration":
                            continue
                        self._variable_declaration_handler(declaration)
                    self._apply_visibility(visibility_map)
                    datatype = symbols.StructureType()
                    for component in self._current_scope.datasymbols:
                        datatype.add(symbols.StructureType.ComponentType(
                            component.name, component.datatype,
                            component.visibility, component.initial_value,
                            component.preceding_comment,
                            component.inline_comment))
                except (NotImplementedError, TypeError, ValueError):
                    datatype = None
        if datatype is None:
            datatype = self._unsupported_derived_type(
                tsnode, statement, name)

        visibility = symtab.default_visibility
        access_nodes = [child for child in statement.children
                        if child.type == "access_specifier"]
        access = access_nodes[0] if access_nodes else None
        if access:
            visibility = (symbols.Symbol.Visibility.PRIVATE
                          if "private" in to_str(access).lower() else
                          symbols.Symbol.Visibility.PUBLIC)
        try:
            existing = symtab.lookup(name)
        except KeyError:
            symtab.add(symbols.DataTypeSymbol(
                name, datatype, visibility=visibility))
        else:
            if not isinstance(existing, symbols.DataTypeSymbol):
                raise ValueError(
                    f"Derived type '{name}' conflicts with another symbol")
            existing.datatype = datatype
            existing.visibility = visibility

    @staticmethod
    def _unsupported_derived_type(
        tsnode: TSNode, statement: TSNode, name: str
    ) -> symbols.UnsupportedFortranType:
        '''Create a backend-compatible unsupported derived-type definition.

        :param tsnode: complete derived-type definition.
        :param statement: opening derived-type statement.
        :param name: derived-type name.

        :returns: unsupported datatype containing an equivalent definition.
        '''
        declaration = to_str(tsnode).strip()
        statement_text = to_str(statement).strip()
        if "::" not in statement_text:
            # The backend needs the separator in order to add visibility to
            # an unsupported declaration. It is optional in this form of a
            # Fortran derived-type statement, so add an equivalent one.
            prefix = statement_text[:-len(name)].rstrip()
            replacement = f"{prefix} :: {name}"
            declaration = replacement + declaration[len(statement_text):]
        return symbols.UnsupportedFortranType(declaration)

    def _interface_handler(
        self, tsnode: TSNode
    ) -> None:
        '''Translate a named interface containing procedure declarations.

        :param tsnode: interface tree-sitter node.

        :raises InternalError: if the closing END INTERFACE is missing.
        :raises NotImplementedError: if the interface has no name.
        :raises NotImplementedError: if a member is not a routine.
        :raises NotImplementedError: if there are no procedure declarations.
        '''
        symtab = self._current_scope
        (statement, *interface_contents,
         end_interface_statement) = tsnode.children
        if end_interface_statement.type != "end_interface_statement":
            raise InternalError(
                f"Unexpected 'interface' tree-sitter children: "
                f"{[child.type for child in tsnode.children]}")
        name_nodes = [child for child in statement.children
                      if child.type == "name"]
        name_node = name_nodes[0] if name_nodes else None
        if not name_node:
            raise NotImplementedError(
                "Abstract and operator interfaces are not supported")
        name = to_str(name_node)
        routines = []
        for procedure in interface_contents:
            if procedure.type != "procedure_statement":
                continue
            from_container = "module" in [
                child.type for child in procedure.children[0].children]
            for method in procedure.children:
                if method.type != "method_name":
                    continue
                routine_name = to_str(method)
                try:
                    routine = symtab.lookup(routine_name)
                except KeyError:
                    routine = symbols.RoutineSymbol(routine_name)
                    symtab.add(routine)
                if not isinstance(routine, symbols.RoutineSymbol):
                    raise NotImplementedError(
                        f"Interface member '{routine_name}' is not a routine")
                routines.append((routine, from_container))
        if not routines:
            raise NotImplementedError(
                "Interfaces containing routine bodies are not supported")
        symtab.add(symbols.GenericInterfaceSymbol(
            name, routines, visibility=symtab.default_visibility))

    def _identifier_handler(
        self, tsnode: TSNode
    ) -> nodes.Reference:
        '''Translate an identifier into a symbol reference.

        :param tsnode: identifier tree-sitter node.

        :returns: a Reference to the symbol.
        '''
        symtab = self._current_scope
        name = to_str(tsnode).lower()
        try:
            symbol = self._current_scope.lookup(name)
        except KeyError:
            symbol = symbols.DataSymbol(
                name, symbols.UnresolvedType(),
                interface=symbols.UnresolvedInterface())
            symtab.add(symbol)
        return nodes.Reference(symbol)

    def _parenthesized_expression_handler(
        self, tsnode: TSNode
    ) -> nodes.DataNode:
        '''Discard parentheses while preserving the enclosed expression.

        :param tsnode: parenthesized-expression tree-sitter node.

        :returns: translated expression inside the parentheses.

        '''
        _open, expression, _close = tsnode.children
        return self._process_nodes(expression, _NodeExpectation.EXPRESSION)

    def _operation(
        self, tsnode: TSNode
    ) -> nodes.UnaryOperation | nodes.BinaryOperation:
        '''Translate a unary or binary operation node.

        :param tsnode: operation tree-sitter node.

        :returns: a unary or binary PSyIR operation.

        :raises InternalError: if the node has neither two nor three children.

        '''
        children = tsnode.children
        if len(children) == 2:
            operator_node, argument = children
            operator = to_str(operator_node).lower()
            return nodes.UnaryOperation.create(
                self._UNARY_OPERATORS[operator],
                self._process_nodes(argument, _NodeExpectation.EXPRESSION))
        if len(children) == 3:
            left, operator_node, right = children
            operator = to_str(operator_node).lower()
            return nodes.BinaryOperation.create(
                self._BINARY_OPERATORS[operator],
                self._process_nodes(left, _NodeExpectation.EXPRESSION),
                self._process_nodes(right, _NodeExpectation.EXPRESSION))
        raise InternalError(
            f"Unexpected '{tsnode.type}' tree-sitter children: "
            f"{[child.type for child in children]}")

    def _call_expression_handler(
        self, tsnode: TSNode
    ) -> nodes.ArrayReference | nodes.StructureReference | nodes.Call:
        '''Translate an array reference, intrinsic or function call.

        Tree-sitter uses the same syntax for these forms. Resolve declared
        arrays and procedures before checking for intrinsic names.

        :param tsnode: call expression in the parse tree.

        :returns: an array or structure reference, or a call.

        :raises NotImplementedError: if an array subscript has a keyword.
        :raises NotImplementedError: if an intrinsic rejects its arguments.
        :raises NotImplementedError: if the symbol cannot be indexed or called.
        '''
        symtab = self._current_scope
        name_node, argument_list = tsnode.children
        if name_node.type == "derived_type_member_expression":
            return self._structure_reference(
                name_node,
                trailing_arguments=argument_list)
        name = to_str(name_node).lower()
        try:
            symbol = self._current_scope.lookup(name)
        except KeyError:
            symbol = None

        if isinstance(symbol, symbols.DataSymbol) and isinstance(
                symbol.datatype, symbols.ArrayType):
            indices = self._arguments(
                argument_list, array_symbol=symbol)
            if any(isinstance(arg, tuple) for arg in indices):
                raise NotImplementedError(
                    "Named subscripts are not supported")
            return nodes.ArrayReference.create(symbol, indices)

        arguments = self._arguments(argument_list)

        # Explicit imports initially create a bare Symbol. Once it is used as
        # a function, specialise it in the same way as for a CALL statement.
        # pylint: disable=unidiomatic-typecheck
        if type(symbol) is symbols.Symbol:
            symbol.specialise(symbols.RoutineSymbol)

        # Resolve declared routines (including generic interfaces) before
        # considering intrinsic names since Fortran permits an intrinsic to
        # be shadowed by a user procedure.
        if isinstance(symbol, symbols.RoutineSymbol):
            return nodes.Call.create(symbol, arguments)

        intrinsics = [item for item in nodes.IntrinsicCall.Intrinsic
                      if item.name.lower() == name]
        intrinsic = intrinsics[0] if intrinsics else None
        if intrinsic:
            try:
                return nodes.IntrinsicCall.create(intrinsic, arguments)
            except (TypeError, ValueError) as err:
                # Preserve parsed intrinsics even if the current PSyIR
                # signature validation is stricter than the grammar.
                raise NotImplementedError(
                    f"Unsupported argument form for intrinsic '{name}'"
                ) from err

        if symbol is not None and not isinstance(
                symbol, symbols.DataTypeSymbol):
            raise NotImplementedError(
                f"'{name}(...)' cannot be classified as an array or call")
        symbol = symbols.RoutineSymbol(name)
        if name not in symtab:
            symtab.add(symbol)
        return nodes.Call.create(symbol, arguments)

    def _arguments(
        self, tsnode: TSNode | None,
        array_symbol: symbols.DataSymbol | None = None
    ) -> list[nodes.DataNode | nodes.Range | tuple[str, nodes.DataNode]]:
        '''Translate an argument or array-subscript list.

        :param tsnode: argument-list tree-sitter node, or ``None``.
        :param array_symbol: array being indexed when ranges are permitted.

        :returns: positional expressions and ``(name, expression)`` tuples.

        :raises NotImplementedError: if a range occurs outside an array
            reference.
        '''
        if tsnode is None:
            return []
        result = []
        dimension = 0
        for child in tsnode.children:
            if child.type in ("(", ")", ","):
                continue
            dimension += 1
            if child.type == "keyword_argument":
                key_node, _equals, value = child.children
                key = to_str(key_node)
                result.append((key, self._process_nodes(
                    value, _NodeExpectation.EXPRESSION)))
            elif child.type == "extent_specifier":
                if array_symbol is None:
                    raise NotImplementedError(
                        "Ranges are only supported in array references")
                result.append(self._range(
                    child, array_symbol, dimension))
            else:
                result.append(self._process_nodes(
                    child, _NodeExpectation.EXPRESSION))
        return result

    def _range(
        self, tsnode: TSNode, symbol: symbols.DataSymbol, dimension: int
    ) -> nodes.Range:
        '''Translate an array-section triplet.

        Use LBOUND and UBOUND to supply any missing bounds in the
        :py:class:`psyclone.psyir.nodes.Range`.

        :param tsnode: extent-specifier tree-sitter node.
        :param symbol: data symbol for the indexed array.
        :param dimension: one-based array dimension being indexed.

        :returns: a range with explicit bounds.

        :raises InternalError: if the range lacks a colon.

        '''
        before, after, colon_present = self._split_extent(tsnode)
        if not colon_present:
            raise InternalError("A range must contain a colon")
        # Preserve the field separated by a second colon. In particular, an
        # absent upper bound in ``lower::step`` must not cause the step to be
        # interpreted as the stop expression.
        second_colon = None
        for index, child in enumerate(after):
            if child.type == ":":
                second_colon = index
                break
        if second_colon is None:
            upper = after
            step_nodes = []
        else:
            upper = after[:second_colon]
            step_nodes = after[second_colon + 1:]
        dim = nodes.Literal(str(dimension),
                            symbols.ScalarType.integer_type())
        start = (self._process_nodes(
            before[0], _NodeExpectation.EXPRESSION) if before else
                 nodes.IntrinsicCall.create(
                     nodes.IntrinsicCall.Intrinsic.LBOUND,
                     [nodes.Reference(symbol), ("dim", dim.copy())]))
        stop = (self._process_nodes(
            upper[0], _NodeExpectation.EXPRESSION) if upper else
                nodes.IntrinsicCall.create(
                    nodes.IntrinsicCall.Intrinsic.UBOUND,
                    [nodes.Reference(symbol), ("dim", dim.copy())]))
        step = (self._process_nodes(
            step_nodes[0], _NodeExpectation.EXPRESSION)
                if step_nodes else None)
        return nodes.Range.create(start, stop, step)

    def _derived_type_member_expression_handler(
        self, tsnode: TSNode
    ) -> nodes.StructureReference:
        '''Translate a structure-component reference.

        :param tsnode: derived-type-member-expression tree-sitter node.

        :returns: a reference to the structure component.

        :raises NotImplementedError: if the structure access is unsupported.
        '''
        return self._structure_reference(tsnode)

    def _structure_reference(
        self, tsnode: TSNode,
        trailing_arguments: TSNode | None = None
    ) -> nodes.StructureReference | nodes.ArrayOfStructuresReference:
        '''Translate nested and indexed structure-component references.

        :param tsnode: tree-sitter node describing the structure access.
        :param trailing_arguments: optional indices attached outside
            ``tsnode`` by a wrapping call-expression node.

        :returns: a PSyIR Reference subtype represeting this structure access.

        :raises NotImplementedError: if the member indices are unsupported.
        :raises NotImplementedError: if the base is not a data symbol.
        '''
        symtab = self._current_scope
        name, indices, members = self._decompose_structure(tsnode)
        if trailing_arguments:
            arguments = self._arguments(trailing_arguments)
            if not members or any(isinstance(arg, tuple)
                                  for arg in arguments):
                raise NotImplementedError(
                    "Unsupported structure member array access")
            members[-1] = (members[-1], arguments)
        try:
            symbol = self._current_scope.lookup(name)
        except KeyError:
            symbol = symbols.DataSymbol(
                name, symbols.UnresolvedType(),
                interface=symbols.UnresolvedInterface())
            symtab.add(symbol)
        if not isinstance(symbol, symbols.DataSymbol):
            raise NotImplementedError(
                "A structure base must be a data symbol")
        if indices:
            return nodes.ArrayOfStructuresReference.create(
                symbol, indices, members)
        return nodes.StructureReference.create(symbol, members)

    def _decompose_structure(
        self, tsnode: TSNode
    ) -> tuple[
        str, list[nodes.DataNode], list[str | tuple[str, list[nodes.DataNode]]]
    ]:
        '''Return base name, base indices and member descriptors.

        Tree-sitter nests call-expression and member-expression nodes for
        accesses such as ``items(i)%vector(2)%x``. Flattening that syntax into
        the descriptor format expected by PSyIR keeps node construction out of
        this recursive routine.

        :param tsnode: identifier, call or member-expression tree-sitter node.

        :returns: base name, base indices and PSyIR member descriptors.

        :raises NotImplementedError: if the access shape is unsupported.
        '''
        if tsnode.type == "identifier":
            return to_str(tsnode).lower(), [], []
        if tsnode.type == "call_expression":
            base, argument_list = tsnode.children
            name, indices, members = self._decompose_structure(base)
            arguments = self._arguments(argument_list)
            if any(isinstance(arg, tuple) for arg in arguments):
                raise NotImplementedError(
                    "Named arguments in structure accesses are not supported")
            if members:
                members[-1] = (members[-1], arguments)
            else:
                indices = arguments
            return name, indices, members
        base, _percent, member = tsnode.children
        name, indices, members = self._decompose_structure(base)
        members.append(to_str(member).lower())
        return name, indices, members

    def _array_literal_handler(
        self, tsnode: TSNode
    ) -> nodes.ArrayConstructor:
        '''Translate a simple array constructor.

        :param tsnode: array-literal tree-sitter node.

        :returns: a PSyIR ArrayConstructor.

        :raises NotImplementedError: for an implied-DO constructor.
        :raises NotImplementedError: for a typed array constructor.
        '''
        if any(child.type == "implied_do_loop_expression"
               for child in tsnode.children):
            raise NotImplementedError(
                "Array constructors with implied-DO loops are not supported")
        if any(child.type in ("intrinsic_type", "derived_type")
               for child in tsnode.children):
            raise NotImplementedError(
                "Typed array constructors are not supported")
        elems = [self._process_nodes(child, _NodeExpectation.EXPRESSION)
                 for child in tsnode.children
                 if child.type not in ("[", "]", "(/", "/)", ",")]
        return nodes.ArrayConstructor.create(elems)

    def _comment_handler(
        self, tsnode: TSNode
    ) -> None:
        '''Ignore comments.

        :param tsnode: comment tree-sitter node.

        '''
        del tsnode

    def _assignment_statement_handler(
        self, tsnode: TSNode
    ) -> nodes.Assignment:
        '''Translate an intrinsic assignment.

        :param tsnode: assignment-statement tree-sitter node.

        :returns: an :py:class:`psyclone.psyir.nodes.Assignment`.

        '''
        left, _equals, right = tsnode.children
        return nodes.Assignment.create(
            self._process_nodes(left, _NodeExpectation.EXPRESSION),
            self._process_nodes(right, _NodeExpectation.EXPRESSION))

    def _pointer_association_statement_handler(
        self, tsnode: TSNode
    ) -> nodes.Assignment:
        '''Translate a simple pointer assignment.

        :param tsnode: pointer-association-statement tree-sitter node.

        :returns: an assignment marked as a pointer association.

        '''
        left, _arrow, right = tsnode.children
        assignment = nodes.Assignment(is_pointer=True)
        assignment.children = [
            self._process_nodes(left, _NodeExpectation.EXPRESSION),
            self._process_nodes(right, _NodeExpectation.EXPRESSION)]
        return assignment

    def _subroutine_call_handler(
        self, tsnode: TSNode
    ) -> nodes.Call:
        '''Translate a CALL statement.

        :param tsnode: subroutine-call tree-sitter node.

        :returns: a PSyIR Call to the subroutine.

        :raises NotImplementedError: for a type-bound procedure call.
        :raises NotImplementedError: if the symbol is not a routine.
        '''
        identifier_nodes = [child for child in tsnode.children
                            if child.type == "identifier"]
        name_node = identifier_nodes[0] if identifier_nodes else None
        if not name_node:
            raise NotImplementedError(
                "Calls through type-bound procedures are not supported")
        symtab = self._current_scope
        name = to_str(name_node).lower()
        try:
            symbol = self._current_scope.lookup(name)
        except KeyError:
            symbol = symbols.RoutineSymbol(name, datatype=symbols.NoType())
            symtab.add(symbol)
        # As above, only a bare forward-reference Symbol may be specialised.
        # pylint: disable=unidiomatic-typecheck
        if type(symbol) is symbols.Symbol:
            symbol.specialise(symbols.RoutineSymbol,
                              datatype=symbols.NoType())
        if not isinstance(symbol, symbols.RoutineSymbol):
            raise NotImplementedError(
                f"Called object '{name}' is not a routine")
        argument_list_nodes = [child for child in tsnode.children
                               if child.type == "argument_list"]
        argument_list = (argument_list_nodes[0]
                         if argument_list_nodes else None)
        args = self._arguments(argument_list)
        return nodes.Call.create(symbol, args)

    def _keyword_statement_handler(
        self, tsnode: TSNode
    ) -> nodes.Node:
        '''Translate a no-argument keyword statement.

        :param tsnode: keyword-statement tree-sitter node.

        :returns: a PSyIR node representing this keyword.

        :raises NotImplementedError: if the statement has arguments.
        :raises NotImplementedError: if the keyword has no PSyIR node.
        '''
        keyword_node, *arguments = tsnode.children
        if arguments:
            raise NotImplementedError(
                "Keyword statements with arguments are not supported")
        keyword = keyword_node.type
        if keyword == "return":
            return nodes.Return()
        raise NotImplementedError(
            f"Fortran '{keyword.upper()}' has no PSyIR node")

    def _if_statement_handler(
        self, tsnode: TSNode
    ) -> nodes.IfBlock:
        '''Translate block and single-line IF statements.

        :param tsnode: if-statement tree-sitter node.

        :returns: the root IfBlock.

        '''
        groups = {}
        for child in tsnode.children:
            groups.setdefault(child.type, []).append(child)
        condition_node, = groups["parenthesized_expression"]
        structural = {
            "if", "parenthesized_expression", "then",
            "end_if_statement", "else_clause", "elseif_clause"
        }
        body_nodes = [child for child in tsnode.children
                      if child.type not in structural]
        else_clause_nodes = groups.get("else_clause", [])
        else_clause = else_clause_nodes[0] if else_clause_nodes else None
        else_ifs = groups.get("elseif_clause", [])
        annotations = []
        if "end_if_statement" not in groups:
            annotations.append("was_single_stmt")
        if_body = self._process_nodes(body_nodes, _NodeExpectation.LIST)
        else_body = None
        if else_clause:
            else_body = self._process_nodes(
                [child for child in else_clause.children
                 if child.type != "else"], _NodeExpectation.LIST)
        for else_if in reversed(else_ifs):
            else_body = [self._if_clause(else_if, else_body)]
        result = nodes.IfBlock.create(
            self._process_nodes(condition_node, _NodeExpectation.EXPRESSION),
            if_body, else_body)
        result.annotations.extend(annotations)
        return result

    def _if_clause(
        self, tsnode: TSNode,
        final_else: list[nodes.Node] | None = None
    ) -> nodes.IfBlock:
        '''Translate an ELSE IF clause recursively.

        :param tsnode: elseif-clause tree-sitter node.
        :param final_else: statements for a following ELSE clause.

        :returns: an annotated :py:class:`~psyclone.psyir.nodes.IfBlock`.
        '''
        groups = {}
        for child in tsnode.children:
            groups.setdefault(child.type, []).append(child)
        condition, = groups["parenthesized_expression"]
        structural = {"else", "if", "parenthesized_expression", "then",
                      "else_clause", "elseif_clause"}
        body = self._process_nodes(
            [child for child in tsnode.children
             if child.type not in structural], _NodeExpectation.LIST)
        trailing_nodes = groups.get("elseif_clause", [])
        trailing = trailing_nodes[0] if trailing_nodes else None
        else_clause_nodes = groups.get("else_clause", [])
        else_clause = else_clause_nodes[0] if else_clause_nodes else None
        otherwise = (
            [self._if_clause(trailing, final_else)] if trailing else
            self._process_nodes(
                [child for child in
                 (else_clause.children if else_clause else [])
                 if child.type != "else"], _NodeExpectation.LIST)
            or final_else)
        result = nodes.IfBlock.create(
            self._process_nodes(condition, _NodeExpectation.EXPRESSION),
            body, otherwise)
        result.annotations.append("was_elseif")
        return result

    def _do_loop_handler(
        self, tsnode: TSNode
    ) -> nodes.Loop | nodes.WhileLoop:
        '''Translate counted, conditional and unconditional DO loops.

        :param tsnode: do-loop tree-sitter node.

        :returns: a PSyIR Loop for a counted loop or a PSyIR WhileLoop otherwise.

        :raises NotImplementedError: for a DO CONCURRENT statement.
        :raises NotImplementedError: if the variable is not a data symbol.
        :raises NotImplementedError: if its datatype is not scalar.
        '''
        (statement, *loop_children,
         _end_do_loop_statement) = tsnode.children
        if any(child.type == "concurrent_statement"
               for child in statement.children):
            raise NotImplementedError("DO CONCURRENT is not supported")
        control_nodes = [child for child in statement.children
                         if child.type == "loop_control_expression"]
        control = control_nodes[0] if control_nodes else None
        while_nodes = [child for child in statement.children
                       if child.type == "while_statement"]
        while_node = while_nodes[0] if while_nodes else None
        body = self._process_nodes(
            loop_children,
            _NodeExpectation.LIST)
        if control:
            parts = [child for child in control.children
                     if child.type not in ("=", ",")]
            variable_ref = self._identifier_handler(parts[0])
            variable = variable_ref.symbol
            if not isinstance(variable, symbols.DataSymbol):
                raise NotImplementedError(
                    "A DO variable must be a data symbol")
            if not isinstance(variable.datatype, symbols.ScalarType):
                if isinstance(variable.datatype, symbols.UnresolvedType):
                    variable.datatype = symbols.ScalarType.integer_type()
                else:
                    raise NotImplementedError(
                        "A DO variable must be a scalar integer")
            step = (self._process_nodes(
                parts[3], _NodeExpectation.EXPRESSION) if len(parts) == 4
                    else nodes.Literal(
                        "1", symbols.ScalarType.integer_type()))
            return nodes.Loop.create(
                variable,
                self._process_nodes(parts[1], _NodeExpectation.EXPRESSION),
                self._process_nodes(parts[2], _NodeExpectation.EXPRESSION),
                step, body)
        if while_node:
            condition_nodes = [child for child in while_node.children
                               if child.type == "parenthesized_expression"]
            condition = condition_nodes[0] if condition_nodes else None
            return nodes.WhileLoop.create(
                self._process_nodes(condition, _NodeExpectation.EXPRESSION),
                body)
        result = nodes.WhileLoop.create(
            nodes.Literal("true", symbols.ScalarType.boolean_type()), body)
        result.annotations.append("was_unconditional")
        return result

    def _where_statement_handler(
        self, tsnode: TSNode
    ) -> nodes.IfBlock:
        '''Translate block and single-statement WHERE constructs.

        :param tsnode: where-statement tree-sitter node.

        :returns: a PSyIR annotated IfBlock.

        :raises NotImplementedError: if an unmasked ELSEWHERE is not last.
        '''
        condition, = [child for child in tsnode.children
                      if child.type == "parenthesized_expression"]
        structural = {"where", "parenthesized_expression",
                      "elsewhere_clause", "end_where_statement"}
        body = self._process_nodes(
            [child for child in tsnode.children
             if child.type not in structural], _NodeExpectation.LIST)
        elsewhere_clauses = [child for child in tsnode.children
                             if child.type == "elsewhere_clause"]
        other = None
        # Masked ELSEWHERE clauses have ELSE-IF semantics and are represented
        # by nested IfBlocks. Constructing the chain backwards makes the
        # following clause the else-body of the current masked clause.
        for elsewhere in reversed(elsewhere_clauses):
            mask_nodes = [child for child in elsewhere.children
                          if child.type == "parenthesized_expression"]
            mask = mask_nodes[0] if mask_nodes else None
            clause_body = self._process_nodes(
                [child for child in elsewhere.children
                 if child.type not in
                 ("elsewhere", "parenthesized_expression")],
                _NodeExpectation.LIST)
            if mask:
                nested = nodes.IfBlock.create(
                    self._process_nodes(
                        mask, _NodeExpectation.EXPRESSION),
                    clause_body, other)
                nested.annotations.append("was_where")
                other = [nested]
            else:
                if other is not None:
                    raise NotImplementedError(
                        "An unmasked ELSEWHERE must be the final clause")
                other = clause_body
        result = nodes.IfBlock.create(
            self._process_nodes(condition, _NodeExpectation.EXPRESSION),
            body, other)
        result.annotations.extend(
            ["was_where"] if any(
                child.type == "end_where_statement"
                for child in tsnode.children
            ) else ["was_where", "was_single_stmt"])
        return result

    def _select_case_statement_handler(
        self, tsnode: TSNode
    ) -> nodes.IfBlock:
        '''Translate SELECT CASE into a nested annotated IF tree.

        Each non-default CASE becomes a nested conditional. CASE DEFAULT
        supplies the final else branch.

        :param tsnode: select-case-statement tree-sitter node.

        :returns: the root of the annotated conditional tree.

        :raises NotImplementedError: if the selector contains a call or
            is an unsupported expression.
        :raises NotImplementedError: if there are no conditional cases.
        '''
        selector_syntax, = [
            child for child in tsnode.children if child.type == "selector"]
        identifier_nodes = [child for child in selector_syntax.children
                            if child.type == "identifier"]
        selector_node = identifier_nodes[0] if identifier_nodes else None
        if selector_node is None:
            selector = self._process_nodes(
                [child for child in
                 selector_syntax.children
                 if child.type not in ("(", ")")][0],
                _NodeExpectation.EXPRESSION)
        else:
            selector = self._process_nodes(
                selector_node, _NodeExpectation.EXPRESSION)
        if selector.walk(nodes.Call) or isinstance(selector, nodes.CodeBlock):
            raise NotImplementedError(
                "SELECT CASE selectors containing calls are not supported")
        cases = [child for child in tsnode.children
                 if child.type == "case_statement"]
        default_body = None
        normal = []
        for case in cases:
            if any(child.type == "default" for child in case.children):
                default_body = self._process_nodes(
                    [child for child in case.children
                     if child.type not in ("case", "default")],
                    _NodeExpectation.LIST)
            else:
                value_lists = [child for child in case.children
                               if child.type == "case_value_range_list"]
                values = value_lists[0] if value_lists else None
                structural = {"case", "(", ")", "case_value_range_list"}
                body = self._process_nodes(
                    [child for child in case.children
                     if child.type not in structural], _NodeExpectation.LIST)
                normal.append((values, body))
        current = default_body
        for values, body in reversed(normal):
            condition = self._case_condition(selector, values)
            block = nodes.IfBlock.create(
                condition, body, current)
            block.annotations.append("was_case")
            current = [block]
        if normal and current and len(current) == 1:
            return current[0]
        raise NotImplementedError(
            "SELECT CASE with only a default clause has no PSyIR equivalent")

    def _case_condition(
        self, selector: nodes.DataNode, values: TSNode
    ) -> nodes.BinaryOperation:
        '''Build a condition for one CASE value/range list.

        :param selector: translated SELECT CASE selector expression.
        :param values: case-value-range-list tree-sitter node.

        :returns: a condition combining values with OR and range bounds with
            AND.

        :raises InternalError: if a case range lacks a colon.
        '''
        conditions = []
        for child in values.children:
            if child.type == ",":
                continue
            if child.type == "extent_specifier":
                before, after, colon_present = self._split_extent(child)
                if not colon_present:
                    raise InternalError(
                        "A CASE extent-specifier must contain a colon")
                parts = []
                if before:
                    parts.append(nodes.BinaryOperation.create(
                        nodes.BinaryOperation.Operator.GE, selector.copy(),
                        self._process_nodes(
                            before[0], _NodeExpectation.EXPRESSION)))
                if after:
                    parts.append(nodes.BinaryOperation.create(
                        nodes.BinaryOperation.Operator.LE, selector.copy(),
                        self._process_nodes(
                            after[0], _NodeExpectation.EXPRESSION)))
                condition = parts[0] if len(parts) == 1 else (
                    nodes.BinaryOperation.create(
                        nodes.BinaryOperation.Operator.AND,
                        parts[0], parts[1]))
            else:
                condition = nodes.BinaryOperation.create(
                    nodes.BinaryOperation.Operator.EQ, selector.copy(),
                    self._process_nodes(
                        child, _NodeExpectation.EXPRESSION))
            conditions.append(condition)
        result = conditions[0]
        for condition in conditions[1:]:
            result = nodes.BinaryOperation.create(
                nodes.BinaryOperation.Operator.OR, result, condition)
        return result

    def _memory_statement(
        self, tsnode: TSNode
    ) -> nodes.IntrinsicCall:
        '''Translate operands of allocation-related statements.

        Array indices preserve the bounds requested by ALLOCATE.

        :param tsnode: allocation-related statement tree-sitter node.

        :returns: a PSyIR IntrinsicCall.

        :raises NotImplementedError: if an object, bound or option is
            unsupported.
        '''
        intrinsic = {
            "allocate_statement": nodes.IntrinsicCall.Intrinsic.ALLOCATE,
            "deallocate_statement": nodes.IntrinsicCall.Intrinsic.DEALLOCATE,
            "nullify_statement": nodes.IntrinsicCall.Intrinsic.NULLIFY,
        }[tsnode.type]
        args = []
        for child in tsnode.children:
            if child.type in (
                    "allocate", "deallocate", "nullify", "(", ")", ","):
                continue
            if child.type == "keyword_argument":
                key, _equals, value = child.children
                args.append((to_str(key),
                             self._process_nodes(
                                 value,
                                 _NodeExpectation.EXPRESSION)))
            elif child.type == "sized_allocation":
                args.append(self._allocation_reference(child))
            else:
                args.append(self._process_nodes(
                    child, _NodeExpectation.EXPRESSION))
        try:
            return nodes.IntrinsicCall.create(intrinsic, args)
        except (TypeError, ValueError) as err:
            raise NotImplementedError(
                f"Unsupported operands for {intrinsic.name}") from err

    def _allocation_reference(
        self, tsnode: TSNode
    ) -> nodes.ArrayReference:
        '''Translate an ALLOCATE object with explicit shape bounds.

        The array indices retain the requested bounds so the backend can
        reproduce the allocation shape.

        :param tsnode: sized-allocation tree-sitter node.

        :returns: a ArrayReference with one range per allocated dimension.

        :raises NotImplementedError: for a structure component.
        :raises NotImplementedError: if the object is not a data symbol.
        '''
        identifier_nodes = [child for child in tsnode.children
                            if child.type == "identifier"]
        ident = identifier_nodes[0] if identifier_nodes else None
        if ident is None:
            raise NotImplementedError(
                "Allocations of structure components are not supported")
        reference = self._identifier_handler(ident)
        if not isinstance(reference.symbol, symbols.DataSymbol):
            raise NotImplementedError(
                "An ALLOCATE object must be a data symbol")
        size_nodes = [child for child in tsnode.children
                      if child.type == "size"]
        size = size_nodes[0] if size_nodes else None
        indices = [
            self._allocation_extent(extent)
            for extent in size.children
            if extent.type not in ("(", ")", ",")]
        return nodes.ArrayReference.create(reference.symbol, indices)

    def _allocation_extent(
        self, tsnode: TSNode
    ) -> nodes.Range:
        '''Translate one requested allocation extent.

        For ``allocate(a(n))``, make the implicit lower bound explicit as
        in ``allocate(a(1:n))``.

        :param tsnode: extent or extent-specifier tree-sitter node.

        :returns: a range with explicit lower and upper bounds.

        :raises NotImplementedError: if the upper bound is missing.
        :raises InternalError: if an extent specifier lacks a colon.
        '''
        lower = nodes.Literal(
            "1", symbols.ScalarType.integer_type())
        if tsnode.type != "extent_specifier":
            return nodes.Range.create(
                lower, self._process_nodes(
                    tsnode, _NodeExpectation.EXPRESSION))

        before, after, colon_present = self._split_extent(tsnode)
        if not colon_present:
            raise InternalError("An allocation extent must contain a colon")
        if before:
            lower = self._process_nodes(
                before[0], _NodeExpectation.EXPRESSION)
        if not after:
            raise NotImplementedError(
                "Allocation upper bound is required")
        return nodes.Range.create(
            lower, self._process_nodes(
                after[0], _NodeExpectation.EXPRESSION))
