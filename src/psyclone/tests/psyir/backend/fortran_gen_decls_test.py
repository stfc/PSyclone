# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2019-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Performs pytest tests on the 'gen_decls()' method of the fortran
    PSyIR backend. '''

import pytest

from psyclone.errors import InternalError
from psyclone.psyir.backend.visitor import VisitorError
from psyclone.psyir.nodes import (
    BinaryOperation,
    Container,
    IntrinsicCall,
    Literal,
    OMPDeclareTargetVariable,
    Reference,
    Return,
    Routine,
)
from psyclone.psyir.symbols import (
    ArgumentInterface,
    ArrayType,
    ContainerSymbol,
    DataSymbol,
    DataTypeSymbol,
    GenericInterfaceSymbol,
    ImportInterface,
    PreprocessorInterface,
    RoutineSymbol,
    ScalarType,
    StaticInterface,
    StructureType,
    Symbol,
    SymbolTable,
    UnresolvedInterface,
    UnresolvedType,
)
from psyclone.tests.utilities import Compile


def test_gen_decls_dependencies(fortran_writer):
    ''' Test that dependencies between parameter declarations are handled. '''
    symbol_table = SymbolTable()
    rlg_sym = DataSymbol("rlg", ScalarType.integer_type(), is_constant=True,
                         initial_value=Literal("8", ScalarType.integer_type()))
    wp_sym = DataSymbol("wp", ScalarType.integer_type(), is_constant=True,
                        initial_value=Reference(rlg_sym))
    var_sym = DataSymbol("var", ScalarType.integer_type(), is_constant=True,
                         initial_value=BinaryOperation.create(
                             BinaryOperation.Operator.ADD,
                             Reference(rlg_sym), Reference(wp_sym)))
    symbol_table.add(var_sym)
    symbol_table.add(wp_sym)
    symbol_table.add(rlg_sym)
    result = fortran_writer.gen_decls(symbol_table)
    assert (result == "integer, parameter :: rlg = 8\n"
                      "integer, parameter :: wp = rlg\n"
                      "integer, parameter :: var = rlg + wp\n")
    # A Symbol can depend upon itself. We can't currently create such a Symbol
    # directly (because we need the symbol to exist in order to make a
    # Reference to it).
    circ_sym = DataSymbol("circle", ScalarType.integer_type(),
                          is_constant=True,
                          initial_value=IntrinsicCall.create(
                              IntrinsicCall.Intrinsic.HUGE,
                              [Reference(var_sym)]))
    # Now that we have the Symbol, update the initial value to refer to it.
    circ_sym.initial_value.arguments[0].replace_with(Reference(circ_sym))
    symbol_table.add(circ_sym)
    result = fortran_writer.gen_decls(symbol_table)
    assert (result == "integer, parameter :: circle = HUGE(circle)\n"
                      "integer, parameter :: rlg = 8\n"
                      "integer, parameter :: wp = rlg\n"
                      "integer, parameter :: var = rlg + wp\n")

    # Check that an (invalid, obviously) circular dependency is handled.
    # Replace "rlg" with a new one that depends on "wp".
    del symbol_table._symbols[rlg_sym.name]
    rlg_sym = DataSymbol("rlg", ScalarType.integer_type(), is_constant=True,
                         initial_value=Reference(wp_sym))
    symbol_table.add(rlg_sym)
    with pytest.raises(VisitorError) as err:
        fortran_writer.gen_decls(symbol_table)
    assert ("Unable to satisfy dependencies for the declarations of ['var', "
            "'wp', 'rlg']" in str(err.value))


def test_gen_decls_imported_dep(fortran_reader, fortran_writer):
    ''' Check that the dependency handling doesn't generate a false positive
    for a dependence on an imported symbol. '''
    code = ("program my_prog\n"
            "  use my_kinds_mod\n"
            "  use other_kinds_mod, only: rdef\n"
            "  integer, parameter :: fbdp = wp\n"
            "  integer, parameter :: obdp = rdef\n"
            "end program my_prog\n")
    psyir = fortran_reader.psyir_from_source(code)
    table = psyir.walk(Routine)[0].symbol_table
    result = fortran_writer.gen_decls(table)
    assert result == ("integer, parameter :: fbdp = wp\n"
                      "integer, parameter :: obdp = rdef\n")


def test_gen_decls_kind_dep(fortran_writer):
    ''' Check that symbols defining precision are accounted for when
    allowing for dependencies between parameter declarations. '''
    table = SymbolTable()
    rdef_sym = DataSymbol(
        "r_def", ScalarType.integer_type(), is_constant=True,
        initial_value=Literal("4", ScalarType.integer_type()))
    wp_sym = DataSymbol("wp", ScalarType.integer_type(), is_constant=True,
                        initial_value=Reference(rdef_sym))
    rdef_type = ScalarType(ScalarType.Intrinsic.REAL, Reference(wp_sym))
    var_sym = DataSymbol("var", rdef_type, is_constant=True,
                         initial_value=Literal("1.0", rdef_type))
    var2_sym = DataSymbol("var2", ScalarType.real_type(), is_constant=True,
                          initial_value=Literal("1.0", rdef_type))
    table.add(var2_sym)
    table.add(var_sym)
    table.add(wp_sym)
    table.add(rdef_sym)
    result = fortran_writer.gen_decls(table)
    assert result == ("integer, parameter :: r_def = 4\n"
                      "integer, parameter :: wp = r_def\n"
                      "real(kind=wp), parameter :: var = 1.0_wp\n"
                      "real, parameter :: var2 = 1.0_wp\n")


def test_gen_decls_case_insensitive(fortran_reader,
                                    fortran_writer):
    '''
    Checks that gen_decls is not case sensitive. We have to
    use the fortran frontend to exercise this.

    '''
    psyir = fortran_reader.psyir_from_source('''\
module my_mod
  implicit none
  integer(kind=AN_int), parameter :: a_second_int = 5_i_def
  integer, parameter :: an_int=6
  Integer, Parameter :: InterpolationLevels(nfieldnames3d) = &
                  [ 2, 0, Huge(InterpolationLevels)/3, 0 ]
  integer, parameter :: nFieldNames3d = 4
  integer, parameter :: I_DEF = 4
end module my_mod''')
    container = psyir.walk(Container)[1]
    result = fortran_writer.gen_decls(container.symbol_table)
    assert result == (
        "integer, parameter :: an_int = 6\n"
        "integer, parameter :: i_def = 4\n"
        "integer, parameter :: nfieldnames3d = 4\n"
        "integer(kind=an_int), parameter :: a_second_int = 5_i_def\n"
        "integer, dimension(nfieldnames3d), parameter :: "
        "InterpolationLevels = [2, 0, HUGE(InterpolationLevels) / 3, 0]\n")


def test_gen_decls(fortran_writer):
    '''Check the FortranWriter class gen_decls method produces the
    expected declarations. Also check that an exception is raised if
    an 'argument' symbol exists in the supplied symbol table and the
    optional argument 'is_module_scope' is set to True.

    '''
    symbol_table = SymbolTable()
    symbol_table.add(ContainerSymbol("my_module"))
    use_statement = DataSymbol("my_use", UnresolvedType(),
                               interface=ImportInterface(
                                   symbol_table.lookup("my_module")))
    symbol_table.add(use_statement)
    local_variable = DataSymbol("local", ScalarType.integer_type())
    symbol_table.add(local_variable)
    dtype = StructureType.create(
        [
            StructureType.ComponentType(
                "flag",
                ScalarType.integer_type(),
                Symbol.Visibility.PUBLIC,
                None,
            )
        ]
    )
    dtype_variable = DataTypeSymbol("field", dtype)
    symbol_table.add(dtype_variable)
    grid_type = DataTypeSymbol("grid_type", UnresolvedType(),
                               interface=ImportInterface(
                                   symbol_table.lookup("my_module")))
    symbol_table.add(grid_type)
    grid_variable = DataSymbol("grid", grid_type)
    symbol_table.add(grid_variable)
    symbol_table.add(DataSymbol(
        "rlg", ScalarType.integer_type(), is_constant=True,
        initial_value=Literal("8", ScalarType.integer_type())))
    result = fortran_writer.gen_decls(symbol_table)
    # If derived type declaration is not inside a module then its components
    # cannot have accessibility attributes.
    assert (result == "integer :: local\n"
                      "integer, parameter :: rlg = 8\n"
                      "type :: field\n"
                      "  integer :: flag\n"
                      "end type field\n"
                      "type(grid_type) :: grid\n")
    # Repeat but specify that these declarations are within a module.
    result = fortran_writer.gen_decls(symbol_table, is_module_scope=True)
    assert (result == "integer, parameter, public :: rlg = 8\n"
                      "integer, public :: local\n"
                      "type(grid_type), public :: grid\n"
                      "type, public :: field\n"
                      "  integer, public :: flag\n"
                      "end type field\n")
    # Add a Symbol with an argument interface.
    argument_variable = DataSymbol("arg", ScalarType.integer_type(),
                                   interface=ArgumentInterface())
    symbol_table.add(argument_variable)
    result = fortran_writer.gen_decls(symbol_table)
    assert (result == "integer :: arg\n"
                      "integer :: local\n"
                      "integer, parameter :: rlg = 8\n"
                      "type :: field\n"
                      "  integer :: flag\n"
                      "end type field\n"
                      "type(grid_type) :: grid\n")
    result = fortran_writer.gen_decls(symbol_table)

    # Add a Symbol with PreprocessorInterface which has to be ignored by
    # the gen_decl method (as no declarations is needed)
    preprocessor_variable = DataSymbol("__LINE__", ScalarType.character_type(),
                                       interface=PreprocessorInterface())
    symbol_table.add(preprocessor_variable)
    result = fortran_writer.gen_decls(symbol_table)
    assert (result == "integer :: arg\n"
                      "integer :: local\n"
                      "integer, parameter :: rlg = 8\n"
                      "type :: field\n"
                      "  integer :: flag\n"
                      "end type field\n"
                      "type(grid_type) :: grid\n")

    # We can't have an argument if these declarations are in a module.
    with pytest.raises(VisitorError) as excinfo:
        _ = fortran_writer.gen_decls(symbol_table, is_module_scope=True)
    assert ("Arguments are not allowed in this context but this symbol table "
            "contains argument(s): '['arg']'." in str(excinfo.value))

    # Add a symbol with a deferred (unknown) interface
    symbol_table.add(DataSymbol("unknown", ScalarType.integer_type(),
                                interface=UnresolvedInterface()))
    with pytest.raises(VisitorError) as excinfo:
        _ = fortran_writer.gen_decls(symbol_table)
    assert ("The following symbols are not explicitly declared or imported "
            "from a module and there are no wildcard imports, generic "
            "interfaces or CodeBlocks which could be bringing them into scope:"
            " 'unknown'" in str(excinfo.value))


def test_gen_decls_with_symbol_directive(fortran_writer):
    '''Check that a symbol's directive follows its declaration.'''
    symbol = DataSymbol("var", ScalarType.integer_type())
    symbol.directives = OMPDeclareTargetVariable()
    symbol_table = SymbolTable()
    symbol_table.add(symbol)

    result = fortran_writer.gen_decls(symbol_table)
    assert result == "integer :: var\n!$omp declare target(var)\n"


def test_gen_decls_char(fortran_writer):
    '''
    Test that various forms of character declaration are handled OK.
    '''
    table = SymbolTable()
    sym1 = DataSymbol("amo", ScalarType(ScalarType.Intrinsic.CHARACTER,
                                        ScalarType.Precision.UNDEFINED,
                                        4))
    table.add(sym1)
    sym2 = DataSymbol("amos",
                      ScalarType(ScalarType.Intrinsic.CHARACTER,
                                 ScalarType.Precision.UNDEFINED,
                                 ScalarType.CharLengthParameter.DEFERRED))
    table.add(sym2)
    sym3 = DataSymbol("amat",
                      ScalarType(ScalarType.Intrinsic.CHARACTER,
                                 ScalarType.Precision.UNDEFINED,
                                 ScalarType.CharLengthParameter.ASSUMED))
    table.add(sym3)
    char_kind = DataSymbol("ckind", ScalarType.integer_type())
    table.add(char_kind)
    sym4 = DataSymbol("amore",
                      ScalarType(ScalarType.Intrinsic.CHARACTER,
                                 Reference(char_kind),
                                 ScalarType.CharLengthParameter.ASSUMED))
    table.add(sym4)
    # When both len and kind are given by expressions.
    sym5 = DataSymbol(
        "philemon",
        ScalarType(ScalarType.Intrinsic.CHARACTER,
                   IntrinsicCall.create(IntrinsicCall.Intrinsic.KIND,
                                        [Reference(sym4)]),
                   IntrinsicCall.create(IntrinsicCall.Intrinsic.LEN,
                                        [Reference(sym4)])))
    table.add(sym5)
    result = fortran_writer.gen_decls(table)
    assert "character(len=4) :: amo" in result
    assert "character(len=:) :: amos" in result
    assert "character(len=*) :: amat" in result
    assert "character(kind=ckind, len=*) :: amore" in result
    assert "character(kind=KIND(amore), len=LEN(amore)) :: philemon" in result


def test_gen_decls_array(fortran_writer):
    '''
    Test that various forms of array declaration are created correctly.
    '''
    atype = ArrayType(ScalarType.real_type(), [3, 5])
    symbol_table = SymbolTable()
    symbol_table.add(DataSymbol("simple", atype))
    result = fortran_writer.gen_decls(symbol_table)
    assert "real, dimension(3,5) :: simple" in result
    # With range
    sym = symbol_table.new_symbol("upper", symbol_type=DataSymbol,
                                  datatype=ScalarType.integer_type())
    atype = ArrayType(ScalarType.real_type(), [(3, 5), (-1, Reference(sym))])
    symbol_table.add(DataSymbol("simple2", atype))
    result = fortran_writer.gen_decls(symbol_table)
    assert "real, dimension(3:5,-1:upper) :: simple2" in result
    # Only an explicit lower bound.
    atype = ArrayType(ScalarType.real_type(),
                      [(3, ArrayType.Extent.ATTRIBUTE)])
    symbol_table.add(DataSymbol("simple3", atype))
    result = fortran_writer.gen_decls(symbol_table)
    assert "real, dimension(3:) :: simple3" in result
    # With default lower bound.
    atype = ArrayType(ScalarType.real_type(),
                      [(1, ArrayType.Extent.ATTRIBUTE)])
    symbol_table.add(DataSymbol("simple4", atype))
    result = fortran_writer.gen_decls(symbol_table)
    assert "real, dimension(:) :: simple4" in result


def test_gen_decls_nested_scope(fortran_writer):
    ''' Test that gen_decls() correctly checks for potential wildcard imports
    of an unresolved symbol in an outer scope.

    '''
    inner_table = SymbolTable()
    inner_table.add(DataSymbol("unknown1", ScalarType.integer_type(),
                               interface=UnresolvedInterface()))
    routine = Routine.create("my_func", inner_table, [Return()])
    cont_table = SymbolTable()
    _ = Container.create("my_mod", cont_table, [routine])

    cont_table.add(ContainerSymbol("my_module"))
    # Innermost symbol table contains "unknown1" and there's no way it can
    # be brought into scope
    with pytest.raises(VisitorError) as err:
        fortran_writer.gen_decls(inner_table)
    assert ("The following symbols are not explicitly declared or imported "
            "from a module and there are no wildcard imports, generic "
            "interfaces or CodeBlocks which could be bringing them into scope:"
            " 'unknown1'" in str(err.value))
    # Add a ContainerSymbol with a wildcard import in the outermost scope
    csym = ContainerSymbol("other_mod")
    csym.wildcard_import = True
    cont_table.add(csym)
    # The inner symbol table contains a symbol with an unresolved interface
    # but nothing that requires an actual declaration
    result = fortran_writer.gen_decls(inner_table)
    assert result == ""
    # Move the wildcard import into the innermost table
    cont_table.remove(csym)
    inner_table.add(csym)
    result = fortran_writer.gen_decls(inner_table)
    assert result == ""


def test_gen_decls_routine_unresolved(fortran_writer):
    '''Test that the gen_decls method accepts routine symbols with
    unresolved interfaces.

    '''
    symbol_table = SymbolTable()
    # Check that a RoutineSymbol representing an intrinsic is OK
    symbol_table.add(RoutineSymbol("nint", interface=UnresolvedInterface()))
    result = fortran_writer.gen_decls(symbol_table)
    assert result == ""

    # Check that a RoutineSymbol representing a user-defined Routine is OK
    symbol_table.add(RoutineSymbol("my_sub", interface=UnresolvedInterface()))
    result = fortran_writer.gen_decls(symbol_table)
    assert result == ""

    # Check that a routine 'symbol' resulting from a call to a type-
    # bound procedure is quietly ignored.
    symbol_table.add(RoutineSymbol("grid%init",
                                   interface=UnresolvedInterface()))
    result = fortran_writer.gen_decls(symbol_table)
    assert result == ""


def test_gen_decls_name_too_long(fortran_writer):
    '''Test that the expected error is raised when the supplied table
    contains a Symbol with a name longer than the internal limit.
    '''
    table = SymbolTable()
    bad_name = 100*"a"
    table.add(DataSymbol(bad_name, ScalarType.integer_type()))
    with pytest.raises(VisitorError) as err:
        fortran_writer.gen_decls(table)
    assert (f"Found a symbol '{bad_name}' with a name greater than "
            f"{fortran_writer.MAX_VARIABLE_NAME_LENGTH} characters in length"
            in str(err.value))


def test_gen_decls_routine_wrong_interface(fortran_writer):
    '''Test that the gen_decls method raises an exception if the interface
    of a routine symbol is of the wrong type.

    '''
    symbol_table = SymbolTable()
    # Add a routine symbol with an unsupported ArgumentInterface
    rsym = RoutineSymbol("arg_sub", interface=ArgumentInterface())
    symbol_table.add(rsym)
    with pytest.raises(VisitorError) as info:
        _ = fortran_writer.gen_decls(symbol_table)
    assert (" Routine symbol 'arg_sub' has 'Argument(Access.UNKNOWN)'. This "
            "is not supported by the Fortran back-end." in str(info.value))


def test_gen_decls_static_variables(fortran_writer):
    '''Test that the gen_decls and gen_vardecl methods add the appropriate
    Fortran attributes to static variables.

    '''
    symbol_table = SymbolTable()
    sym = DataSymbol("v1", datatype=ScalarType.integer_type(),
                     interface=StaticInterface())
    symbol_table.add(sym)
    assert "integer, save :: v1" in fortran_writer.gen_decls(symbol_table)
    assert "integer, save :: v1" in fortran_writer.gen_vardecl(sym)
    sym.initial_value = 1
    sym.is_constant = True
    assert "parameter :: v1 = 1" in fortran_writer.gen_vardecl(sym)


def test_gen_decls_comments(fortran_writer):
    '''Test that the gen_vardecl method adds comments to the Fortran code
    when the symbol has a description.

    '''
    sym = DataSymbol("v1", datatype=ScalarType.integer_type(),
                     initial_value=Literal("1", ScalarType.integer_type()),
                     is_constant=True)
    sym.preceding_comment = "Preceding comment"
    sym.inline_comment = "Inline comment"
    result = fortran_writer.gen_vardecl(sym)
    expected = ("! Preceding comment\n"
                "integer, parameter :: v1 = 1 ! Inline comment")
    assert expected in result

    sym2 = DataSymbol("v2", datatype=ScalarType.integer_type(),
                      initial_value=Literal("2", ScalarType.integer_type()),
                      is_constant=True)
    sym2.preceding_comment = "Preceding comment\nwith newline"
    sym2.inline_comment = "Inline comment"
    result = fortran_writer.gen_vardecl(sym2)
    expected = ("! Preceding comment\n"
                "! with newline\n"
                "integer, parameter :: v2 = 2 ! Inline comment")
    assert expected in result


@pytest.mark.parametrize("visibility", ["public", "private"])
def test_visibility_abstract_interface(fortran_reader, fortran_writer,
                                       visibility):
    '''Test that PSyclone's Fortran backend successfully writes out
    public/private clauses and symbols when the symbol's declaration
    is hidden in an abstract interface.

    '''
    code = (
        f"module test\n"
        f"  abstract interface\n"
        f"     subroutine update_interface()\n"
        f"     end subroutine update_interface\n"
        f"  end interface\n"
        f"  {visibility} :: update_interface\n"
        f"contains\n"
        f"  subroutine alg()\n"
        f"  end subroutine alg\n"
        f"end module test\n")
    psyir = fortran_reader.psyir_from_source(code)
    result = fortran_writer(psyir)
    # The default visibility is PUBLIC so it is always output by
    # the backend.
    assert "public\n" in result
    if visibility == "public":
        # The generic PUBLIC visibility covers all symbols so we do
        # not need to output "public :: update_interface".
        assert "public :: update_interface" not in result
    if visibility == "private":
        assert "private :: update_interface" in result


def test_procedure_interface(fortran_writer):
    '''Test that the Fortran backend correctly recreates an interface
    declaration from a GenericInterfaceSymbol.
    '''
    symbol_table = SymbolTable()
    isub = GenericInterfaceSymbol("subx", [(RoutineSymbol("sub1"), False),
                                           (RoutineSymbol("sub2"), True)])
    symbol_table.add(isub)
    out = fortran_writer.gen_decls(symbol_table)
    assert "interface subx" in out
    assert "procedure :: sub1" in out
    assert "module procedure :: sub2" in out
    assert "end interface subx" in out


def test_gen_interfacedecl(fortran_writer):
    '''
    Test the gen_interfacedecl() method directly. That it raises the expected
    error if not supplied with a GenericInterfaceSymbol but otherwise generates
    correct Fortran.

    '''
    with pytest.raises(InternalError) as err:
        fortran_writer.gen_interfacedecl("not a symbol")
    assert ("gen_interfacedecl only supports 'GenericInterfaceSymbol's but "
            "got 'str'" in str(err.value))
    isub = GenericInterfaceSymbol("subx", [(RoutineSymbol("sub1"), False),
                                           (RoutineSymbol("sub2"), True)])
    out = fortran_writer.gen_interfacedecl(isub)
    assert (out == '''interface subx
  module procedure :: sub2
  procedure :: sub1
end interface subx
''')
    # Check we get the preceding comment as expected
    isub.preceding_comment = "Here is my preceding comment"
    out = fortran_writer.gen_interfacedecl(isub)
    assert (out == """\
! Here is my preceding comment
interface subx
  module procedure :: sub2
  procedure :: sub1
end interface subx
""")


def test_non_param_in_param_decln(fortran_reader, fortran_writer, tmp_path):
    '''Check that declarations are ordered correctly when we have a
    parameter declaration that depends upon a non-parameter symbol.'''
    code = '''
    module mymod
        integer, parameter :: x = 1
        integer, parameter :: j = 9
        integer :: i
        real, parameter :: threshold_Wavelength(j, k) &
        = reshape( [REAL :: &
        1.3, 1.5, 1.6, 1.7, &
        (0.0, i=1, k-4), &
        1.2, 1.4, 1.2, &
        (0.0, i=1, k-3), &
        (0.0, i=1, k), &
        (0.0, i=1, k), &
        (0.0, i=1, k), &
        (0.0, i=1, k), &
        (0.0, i=1, k), &
        (0.0, i=1, k), &
        (0.0, i=1, k)], shape=[j, k] )
        ! This isn't standards-compliant Fortran but the PSyclone frontend
        ! doesn't check. This lets us test the backend.
        integer, parameter :: k = 12
    end module
'''
    psyir = fortran_reader.psyir_from_source(code)
    output = fortran_writer(psyir)
    assert """\
  integer, parameter, public :: j = 9
  integer, parameter, public :: k = 12
  integer, parameter, public :: x = 1
  integer, public :: i
  real, dimension(j,k), parameter, public :: threshold_wavelength = \
RESHAPE([REAL :: 1.3, 1.5, 1.6, 1.7, (0.0, i = 1, k - 4), 1.2, 1.4, 1.2, \
(0.0, i = 1, k - 3), (0.0, i = 1, k), (0.0, i = 1, k), (0.0, i = 1, k), \
(0.0, i = 1, k), (0.0, i = 1, k), (0.0, i = 1, k), (0.0, i = 1, k)], [j, k])
  public""" in output
    assert Compile(tmp_path).string_compiles(output)


def test_abstract_interface_decln(fortran_reader, fortran_writer):
    ''' Check that an abstract interface that depends on a previous type
    declaration is output after it.
    '''
    code = '''\
  module test_mod
    use some_mod

    TYPE ftam_typ
      TYPE(ftam_ctl_typ) :: fctl
      TYPE(ftrj_typ) :: ftrj
      TYPE(foce_typ) :: foce_b
      TYPE(finc_typ) :: finc_tl, finc_ad
      INTEGER :: itst_adj, itst_tan
      INTEGER :: istart, iend

      PROCEDURE(rst_interface)  , POINTER :: initialiseTL
      PROCEDURE(model_interface), POINTER :: stepTL
      PROCEDURE(fin_interface)  , POINTER :: finaliseAD

    CONTAINS
      PROCEDURE :: setup    => tam_setup
      PROCEDURE :: del      => tam_del
      PROCEDURE :: adj_test => tam_adj_test
    END TYPE ftam_typ

    ABSTRACT INTERFACE

      ! This interface depends on the 'ftam_typ' type but that type
      ! references this interface.
      SUBROUTINE rst_interface(self, piom_ctl, pvar_ctl)
        IMPORT :: fiom_ctl_typ, fvar_ctl_typ

        CLASS(ftam_typ), INTENT(INOUT) :: self
        TYPE(fiom_ctl_typ) :: piom_ctl
        TYPE(fvar_ctl_type) :: pvar_ctl
      END SUBROUTINE rst_interface
    END INTERFACE
  end module test_mod'''
    psyir = fortran_reader.psyir_from_source(code)
    output = fortran_writer(psyir)
    # The abstract interface must come after the definition of the type(s)
    # that it references.
    assert """  end type ftam_typ
  abstract interface
  subroutine rst_interface(self, piom_ctl, pvar_ctl)
    import :: fiom_ctl_typ, fvar_ctl_typ
    class(ftam_typ), intent(inout) :: self""" in output


def test_arguments_with_deps(fortran_reader, fortran_writer):
    '''
    Check that subroutine arguments that depend on other subroutine
    arguments are declared after them.
    '''
    code = """
  subroutine a_test(dims_real_array, real_array)
    use kinds_mod, only: r_def, i_def
    implicit none
    ! gfortran 13.2.0 doesn't accept this ordering of declarations.
    real(kind=r_def), dimension(dims_real_array(1),dims_real_array(2)), \
intent(in) :: real_array
    integer(kind=i_def), dimension(2), intent(in) :: dims_real_array
  end subroutine a_test"""
    psyir = fortran_reader.psyir_from_source(code)
    output = fortran_writer(psyir)
    assert """
  use kinds_mod, only : i_def, r_def
  integer(kind=i_def), dimension(2), intent(in) :: dims_real_array
  real(kind=r_def), dimension(dims_real_array(1),dims_real_array(2)), \
intent(in) :: real_array""" in output


def test_unsupported_decl_with_deps(fortran_reader, fortran_writer):
    '''
    Check that dependencies are respected when they occur within an
    UnsupportedType.
    '''
    code = """
    module test_mod
    implicit none
      integer, parameter :: ilenwmo = 58
      ! The 'pointer' attribute is not supported.
      character(len = ilenwmo), dimension(:), pointer, public :: cdwmo
    end module test_mod"""
    psyir = fortran_reader.psyir_from_source(code)
    output = fortran_writer(psyir)
    assert """\
  integer, parameter, public :: ilenwmo = 58
  character(len = ilenwmo), """ in output


def test_complex_decl_with_deps(fortran_reader, fortran_writer, tmp_path):
    '''
    Test that dependencies within a declaration of a complex variable are
    handled OK.

    '''
    code = """
    module test_mod
      implicit none
      ! This ordering of declarations is not valid Fortran but fparser2 doesn't
      ! check and this lets us mimic the fact that symbols can be added to
      ! a SymbolTable in any order.
      complex(kind=dp), dimension(np) :: myvar = i
      complex, parameter :: i = (0,1)
      integer :: a_var
      integer, parameter :: np = 5
      integer, parameter :: dp = KIND(1.0d0)
    end module test_mod"""
    psyir = fortran_reader.psyir_from_source(code)
    output = fortran_writer(psyir)
    assert """\
  complex, parameter, public :: i = (0, 1)
  integer, parameter, public :: dp = KIND(1.0d0)
  integer, parameter, public :: np = 5
  integer, public :: a_var
  complex(kind=dp), dimension(np), save, public :: myvar = i""" in output
    assert Compile(tmp_path).string_compiles(output)


def test_procedure_declaration_pointers(fortran_reader, fortran_writer):
    ''' Check that the procedure declarations are generated, and they have the
    required attributes added into them.
    '''

    # The inteface name purposely include public and save interface in their
    # names to check that this do not confuse the function that adds the
    # attributes
    code = """
    module procedures
        use other
        procedure(my_inter) proc_ptr_private
        procedure(my_public_inter) :: proc_ptr_public
        public proc_ptr_public
        private proc_ptr_private
        implicit none
        contains
        subroutine test
            procedure(my_save_inter), pointer :: proc_ptr => null()

            save proc_ptr

            ! They can be assinged to
            proc_ptr => my_func
            ! Called
            call proc_ptr(10.0, 5.0)
            ! Or passed as arguments
            call other_func(proc_ptr)

        end subroutine test
    end module procedures
    """
    psyir = fortran_reader.psyir_from_source(code)
    output = fortran_writer(psyir)
    assert "procedure(my_inter), private :: proc_ptr_private\n" in output
    assert "procedure(my_public_inter), public :: proc_ptr_public\n" in output
    assert ("procedure(my_save_inter), pointer, save :: proc_ptr => null()\n"
            in output)


def test_structure_initialiser(fortran_reader, fortran_writer):
    ''' Check a variable declaration with a structure intialiser.'''
    code = """
    subroutine my_sub
        use some_mod
        type(some_type), parameter :: x = some_type()
    end subroutine my_sub
    """
    psyir = fortran_reader.psyir_from_source(code)
    table = psyir.walk(Routine)[0].symbol_table
    result = fortran_writer.gen_decls(table)
    assert "type(some_type), parameter :: x = some_type()\n" in result


def test_subroutine_with_external_interface_module(fortran_reader,
                                                   fortran_writer):
    '''Test that we get the correct output when we have an unamed interface
    in the containing module.
    '''
    code = """module interface_example
    implicit none
    interface
       subroutine func(i)
          integer, intent(inout) :: i
        end subroutine func
    end interface

    contains

    subroutine test()
      real func
    end subroutine test
    end module"""
    psyir = fortran_reader.psyir_from_source(code)
    correct = """module interface_example
  implicit none
  interface
  subroutine func(i)
    integer, intent(inout) :: i
  end subroutine func
end interface
  public

  contains
  subroutine test()
    real :: func


  end subroutine test

end module interface_example"""
    assert correct in fortran_writer(psyir)
