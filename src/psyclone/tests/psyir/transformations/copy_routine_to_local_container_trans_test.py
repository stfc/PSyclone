# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2022-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Tests of the CopyRoutineToLocalContainerTrans PSyIR transformation. '''

import re
import warnings

import pytest
from fparser.common.readfortran import FortranStringReader

from psyclone.parse import ModuleManager
from psyclone.psyGen import CodedKern, Kern
from psyclone.psyir.frontend.fortran import FortranReader
from psyclone.psyir.nodes import (
    Call,
    CodeBlock,
    Container,
    Fparser2CodeBlock,
    IntrinsicCall,
    Routine,
    Schedule,
)
from psyclone.psyir.symbols import (
    ContainerSymbol,
    DataSymbol,
    GenericInterfaceSymbol,
    ImportInterface,
    RoutineSymbol,
    ScalarType,
    StaticInterface,
    Symbol,
    SymbolError,
    UnresolvedInterface,
)
from psyclone.psyir.transformations import (
    CopyRoutineToLocalContainerTrans,
    OMPDeclareTargetTrans,
    TransformationError,
)
from psyclone.tests.gocean_build import GOceanBuild
from psyclone.tests.lfric_build import LFRicBuild
from psyclone.tests.utilities import (
    Compile,
    count_lines,
    get_invoke,
    make_external_module,
)
from psyclone.transformations import ACCRoutineTrans

TEST_LOGGER = ("psyclone.psyir.transformations."
               "copy_routine_to_local_container_trans")


def test_module_inline_constructor_and_str():
    ''' Test that the transformation can be created and stringified. '''
    inline_trans = CopyRoutineToLocalContainerTrans()
    assert (str(inline_trans) == "Copy the routine associated with a (Kernel) "
            "call into the Container of the call site.")


def test_validate_inline_error_if_not_kernel(fortran_reader):
    ''' Test that the inline transformation fails if the object being
    passed is not a kernel or a Call or if it is an IntrinsicCall.'''
    _, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                           idx=0, dist_mem=False)
    schedule = invoke.schedule
    kern_call = schedule.children[0].loop_body[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    with pytest.raises(TransformationError) as err:
        inline_trans.apply(kern_call)
    assert ("Target of a CopyRoutineToLocalContainerTrans must be a "
            "sub-class of psyGen.CodedKern or psyir.nodes.Call but "
            "got 'GOLoop'" in
            str(err.value))
    # Test when it is an IntrinsicCall.
    psyir = fortran_reader.psyir_from_source('''\
module my_mod
  contains
subroutine my_sub
  real :: a, b
  a = sin(b)
end subroutine my_sub
end module my_mod
''')
    call = psyir.walk(Call)[0]
    with pytest.raises(TransformationError) as err:
        inline_trans.apply(call)
    assert ("Cannot module-inline a call to an intrinsic (got 'SIN(b)')"
            in str(err.value))


def test_validate_with_imported_subroutine_call():
    ''' Test that the module inline transformation supports kernels with
    call nodes that reference an imported symbol. '''
    _, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                           idx=0, dist_mem=False)
    schedule = invoke.schedule
    kern_call = schedule.walk(CodedKern)[0]
    # Create a call to made up subroutine and module symbols
    kern_schedules = kern_call.get_callees()
    kern_schedule = kern_schedules[0]
    mymod = kern_schedule.symbol_table.new_symbol(
            "mymod",
            symbol_type=ContainerSymbol)
    myfunc = kern_schedule.symbol_table.new_symbol(
            "myfunc",
            symbol_type=RoutineSymbol,
            interface=ImportInterface(mymod))
    kern_schedule.addchild(Call.create(myfunc))

    # The validate should succeed
    inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans.validate(kern_call)


def test_validate_invalid_get_callees(monkeypatch):
    '''Check that the validate method in the class KernelTrans raises an
    exception if the kernel code can not be retrieved.

    '''
    kernel_trans = CopyRoutineToLocalContainerTrans()
    _, invoke = get_invoke("single_invoke_kern_with_global.f90",
                           api="gocean", idx=0)
    sched = invoke.schedule
    kernels = sched.walk(Kern)
    kernel = kernels[0]

    def raise_symbol_error():
        '''Simple function that raises SymbolError.'''
        raise SymbolError("error")
    monkeypatch.setattr(kernel, "get_callees", raise_symbol_error)
    with pytest.raises(TransformationError) as err:
        kernel_trans.apply(kernel)
    assert ("CopyRoutineToLocalContainerTrans failed to retrieve PSyIR "
            "for Kernel 'kernel_with_global_code' due to: " in str(err.value))


def test_validate_no_inline_global_var(parser):
    ''' Check that we refuse to in-line a kernel that accesses a global
    variable. '''
    inline_trans = CopyRoutineToLocalContainerTrans()
    _, invoke = get_invoke("single_invoke_kern_with_global.f90",
                           api="gocean", idx=0)
    sched = invoke.schedule
    kernels = sched.walk(Kern)
    with pytest.raises(TransformationError) as err:
        inline_trans.validate(kernels[0])
    assert ("Kernel 'kernel_with_global_code' contains accesses to 'alpha' "
            "which is declared in the callee module scope" in str(err.value))

    # Check that the issue is also reported if the symbol is inside a
    # Codeblock
    reader = FortranStringReader('''
    subroutine mytest
        alpha = alpha + 1
    end subroutine mytest''')
    stmt = parser(reader).children[0].children[1]
    block = Fparser2CodeBlock(stmt, CodeBlock.Structure.STATEMENT)
    kschedules = kernels[0].get_callees()
    ksched = kschedules[0]
    ksched.pop_all_children()
    ksched.addchild(block)

    with pytest.raises(TransformationError) as err:
        inline_trans.validate(kernels[0])
    assert ("'kernel_with_global_code' contains accesses to 'alpha' which is "
            "declared in the callee module scope." in str(err.value))

    # Check that a symbol of unknown origin within a CodeBlock is caught.
    reader = FortranStringReader('''
    subroutine mytest
        unknown = unknown + 1
    end subroutine mytest''')
    stmt = parser(reader).children[0].children[1]
    block = Fparser2CodeBlock(stmt, CodeBlock.Structure.STATEMENT)
    kschedules = kernels[0].get_callees()
    ksched = kschedules[0]
    ksched.pop_all_children()
    ksched.addchild(block)
    table = ksched.symbol_table
    # Remove symbols that refer to 'go_wp' in outer scope.
    table._symbols.pop("field_old")
    table._symbols.pop("field_new")
    table._symbols.pop("field")
    with pytest.raises(TransformationError) as err:
        inline_trans.validate(kernels[0])
    assert ("Kernel 'kernel_with_global_code' contains accesses to 'unknown' "
            "but the origin of this signature is unknown" in
            str(err.value))

    # But make sure that an IntrinsicCall routine name is not considered
    # a global symbol, as they are implicitly declared everywhere
    kschedules = kernels[0].get_callees()
    ksched = kschedules[0]
    ksched.pop_all_children()
    ksched.addchild(
        IntrinsicCall.create(IntrinsicCall.Intrinsic.DATE_AND_TIME, []))
    inline_trans.validate(kernels[0])


def test_call_includes_interface_call(monkeypatch, fortran_reader,
                                      fortran_writer, tmp_path):
    '''
    Test when a Kernel includes one or more calls to a locally-defined
    generic interface. This is supported so long as all routines referred
    to in the interface are also local. Also tests that recursion doesn't
    cause problems. Case of the routine and interface names is deliberately
    mixed.

    '''
    psy, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                             idx=0, dist_mem=False)
    schedule = invoke.schedule
    # Get a valid kernel and then monkeypatch it to the case we want to test.
    kern_call = schedule.children[1].loop_body[0].loop_body[0]
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
      use another_mod, only: sub3, sub4
      implicit none
      private
      ! An interface referring only to local routines
      interface AN_interface
        module procedure sub1, sUB2
      end interface
      ! An interface containing a single, local routine
      interface just_the_ONE
        module procedure SUB1
      end interface just_the_ONE
      ! An interface to routines defined in an external module
      interface a_2nd_interface
        procedure sub3, Sub4
      end interface
      public compute_cv_code, tricky_code
    contains
      subroutine compute_cv_code(i, j, fld1_data, fld2_data, fld3_data)
        integer, intent(in) :: i, j
        real(8), dimension(:,:) :: fld1_data, fld2_data, fld3_data
        ! Subroutine body containing three calls to the interfaces defined
        ! within the Container.
        call an_interface(1)
        call an_interface(1.0)
        call JUST_THE_one(1)
      end subroutine compute_cv_code
      subroutine tricky_code()
        ! Subroutine body containing a call to a second interface which
        ! includes external routines in its definition.
        call an_interface(1)
        call a_2nd_interface(1.0)
      end subroutine tricky_code
      subroutine sub1(iarg)
        integer, intent(in) :: iarg
        ! This is a recursive call. (Valid Fortran2018 and later.)
        call an_Interface(iarg)
      end subroutine sub1
      subroutine Sub2(rarg)
        real, intent(in) :: rarg
      end subroutine sub2
    end module my_mod
    ''')
    routines = psyir.walk(Routine)
    monkeypatch.setattr(kern_call, "_schedules", [routines[0]])
    trans = CopyRoutineToLocalContainerTrans()
    trans.apply(kern_call)
    output = fortran_writer(schedule.parent).lower()
    assert """\
  interface an_interface_inlined_
    module procedure :: sub1_inlined_
    module procedure :: sub2_inlined_
  end interface an_interface_inlined_""" in output
    # Check that an interface containing just a single routine is correctly
    # inlined.
    assert """\
  interface just_the_one_inlined_
    module procedure :: sub1_inlined_
  end interface just_the_one_inlined_""" in output
    assert "subroutine sub1_inlined_" in output
    assert "subroutine sub2_inlined_" in output
    assert "subroutine compute_cv_code_inlined_" in output
    assert "call compute_cv_code_inlined_" in output
    assert "call an_interface_inlined_" in output
    assert "call just_the_one_inlined_" in output

    assert GOceanBuild(tmp_path).code_compiles(psy)

    # Validation should fail for the second routine 'tricky_code' because it
    # calls an interface that includes external routines.
    monkeypatch.setattr(kern_call, "_schedules", [routines[1]])
    with pytest.raises(TransformationError,
                       match=("because it contains a call to generic interface"
                              " 'a_2nd_interface' and that interface includes "
                              "external routine 'sub3'")):
        trans.validate(kern_call)


def test_call_includes_call_with_shadow(fortran_reader, fortran_writer,
                                        monkeypatch):
    '''
    Test that a call to a shadowed routine is preserved when module
    inlining.
    '''
    psy, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                             idx=0, dist_mem=False)
    schedule = invoke.schedule
    # Get a valid kernel and then monkeypatch it to the case we want to test.
    kern_call = schedule.children[1].loop_body[0].loop_body[0]
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
      implicit none
      private
      ! An interface referring only to local routines
      interface AN_interface
        module procedure :: with_shadow
      end interface
      public compute_cv_code, tricky_code
    contains
      subroutine compute_cv_code(i, j, fld1_data, fld2_data, fld3_data)
        integer, intent(in) :: i, j
        real(8), dimension(:,:) :: fld1_data, fld2_data, fld3_data
        call step1()
      end subroutine compute_cv_code
      subroutine step1()
        call an_interface()
      end subroutine step1
      subroutine with_shadow(arg)
        use some_other_mod, only: an_interface
        real, intent(in) :: arg
        ! calls the imported 'an_interface', *not* the local one.
        call an_interface()
      end subroutine with_shadow
    end module my_mod
    ''')
    routines = psyir.walk(Routine)
    monkeypatch.setattr(kern_call, "_schedules", [routines[0]])
    trans = CopyRoutineToLocalContainerTrans()
    trans.apply(kern_call)
    output = fortran_writer(schedule.parent).lower()
    # Check that the call to a shadowed routine is left intact.
    assert """\
  interface an_interface_inlined_
    module procedure :: with_shadow_inlined_
  end interface an_interface_inlined_""" in output
    assert """\
  subroutine with_shadow_inlined_(arg)
    use some_other_mod, only : an_interface
    real, intent(in) :: arg

    call an_interface()""" in output


def test_call_with_unresolved_call_rejected(fortran_reader, monkeypatch):
    '''
    Test that a call to a potentially unresolved symbol somewhere down the
    stack is rejected.
    '''
    _, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                           idx=0, dist_mem=False)
    schedule: Schedule = invoke.schedule
    # Get a valid kernel and then monkeypatch it to the case we want to test.
    kern_call = schedule.children[1].loop_body[0].loop_body[0]
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
      implicit none
      private
      ! An interface referring only to local routines
      interface AN_interface
        module procedure :: with_unknown_shadow
      end interface
      public compute_cv_code
    contains
      subroutine compute_cv_code(i, j, fld1_data, fld2_data, fld3_data)
        integer, intent(in) :: i, j
        real(8), dimension(:,:) :: fld1_data, fld2_data, fld3_data
        call step1()
      end subroutine compute_cv_code
      subroutine step1()
        call an_interface()
      end subroutine step1
      subroutine with_unknown_shadow(iarg)
        use some_other_mod
        integer, intent(in) :: iarg
        ! calls the imported 'an_interface' but this is not obvious
        call an_interface()
      end subroutine with_unknown_shadow
    end module my_mod
    ''')
    routines = psyir.walk(Routine)
    monkeypatch.setattr(kern_call, "_schedules", [routines[0]])
    trans = CopyRoutineToLocalContainerTrans()
    with pytest.raises(TransformationError):
        trans.validate(kern_call)


def test_apply_name_clashes():
    ''' Test that if the module-inline transformation finds the kernel name
    already used in the Container scope it renames the copy appropriately.
    '''
    # Use LFRic example with a repeated CodedKern
    _, invoke = get_invoke("4.6_multikernel_invokes.f90", "lfric", idx=0,
                           dist_mem=False)
    schedule = invoke.schedule
    coded_kern = schedule.children[0].loop_body[0]
    inline_trans = CopyRoutineToLocalContainerTrans()

    # Check that name clashes which are not subroutines are handled - add a
    # Symbol to the Container symbol table that will clash with the proposed
    # new name of the copy of the routine.
    schedule.parent.symbol_table.add(DataSymbol("ru_code_inlined_",
                                                ScalarType.real_type()))
    inline_trans.apply(coded_kern)
    assert coded_kern.name == "ru_code_inlined__1"
    # Calling apply() a second time should leave things unchanged as the
    # transformation should spot that the target is already local.
    assert inline_trans._target_is_local(coded_kern)
    inline_trans.apply(coded_kern)
    assert coded_kern.name == "ru_code_inlined__1"


def test_apply_routine_name_clashes():
    ''' Test that the module-inline transformation copes when the kernel name
    is already used by another Routine in the Container scope.'''
    inline_trans = CopyRoutineToLocalContainerTrans()
    # Use LFRic example with a repeated CodedKern
    psy, invoke = get_invoke("4.6_multikernel_invokes.f90", "lfric", idx=0,
                             dist_mem=False)
    schedule = invoke.schedule
    coded_kern = schedule.children[0].loop_body[0]

    # Check that if a subroutine with the same name already exists
    # everything still works.
    schedule.parent.addchild(Routine.create("ru_code_inlined_"))
    inline_trans.apply(coded_kern)
    assert coded_kern.name == "ru_code_inlined__1"

    output = str(psy.gen)
    assert output.count("end subroutine ru_code_inlined__1") == 1


def test_validate_unsupported_symbol_shadowing(fortran_reader, monkeypatch):
    ''' Test that the validate method refuses to transform a kernel which
    contains local variables that shadow a module name that would need to
    be brought into the subroutine scope.'''

    _, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                           idx=0, dist_mem=False)
    schedule = invoke.schedule
    kern_call = schedule.children[1].loop_body[0].loop_body[0]

    # Manually set the kernel to the desired problematic code
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod, only: r_def
        contains
        subroutine compute_cv_code()
            real :: external_mod
            real :: a
            a = external_mod + 1
        end subroutine compute_cv_code
    end module my_mod
    ''')
    routine = psyir.walk(Routine)[0]
    monkeypatch.setattr(kern_call, "_schedules", [routine])

    # and try to apply the transformation
    inline_trans = CopyRoutineToLocalContainerTrans()
    with pytest.raises(TransformationError) as err:
        inline_trans.apply(kern_call)
    assert ("Kernel 'compute_cv_code' cannot be module-inlined because the "
            "subroutine contains a symbol 'external_mod' which shadows the "
            "name of a module that it may need to import." in str(err.value))

    # Repeat the same with a wildcard import
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod
        contains
        subroutine compute_cv_code()
            real :: external_mod
            real :: a
            a = external_mod + 1
        end subroutine compute_cv_code
    end module my_mod
    ''')
    routine = psyir.walk(Routine)[0]
    monkeypatch.setattr(kern_call, "_schedules", [routine])

    # and try to apply the transformation
    with pytest.raises(TransformationError) as err:
        inline_trans.apply(kern_call)
    assert ("Kernel 'compute_cv_code' cannot be module-inlined because the "
            "subroutine contains a symbol 'external_mod' which shadows the "
            "name of a module that it may need to import." in str(err.value))

    # But it is fine if it shadows itself
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod
        contains
        subroutine compute_cv_code()
            use external_mod
            real :: a
            a = external_mod + 1
        end subroutine compute_cv_code
    end module my_mod
    ''')
    routine = psyir.walk(Routine)[0]
    monkeypatch.setattr(kern_call, "_schedules", [routine])

    container = kern_call.ancestor(Container)
    rsym = container.symbol_table.lookup("compute_cv_code")
    assert rsym.is_import

    inline_trans.apply(kern_call)

    # A RoutineSymbol should have been added to the Container symbol table.
    rsym = container.symbol_table.lookup("compute_cv_code_inlined_")
    assert isinstance(rsym, RoutineSymbol)
    assert not rsym.is_import
    assert rsym.visibility == Symbol.Visibility.PRIVATE


def test_validate_already_existing_local_routine(fortran_reader, caplog):
    '''Test that validate accepts a call to a routine that is already present
    in the current Container.'''
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        integer, parameter :: r_def = kind(1.0d0)
        contains
        subroutine compute_cv_code()
            real(kind=r_def) :: a
            call do_something(a)
        end subroutine compute_cv_code
        subroutine do_something(arg)
          real(kind=r_def), intent(inout) :: arg
          arg = arg + 3.14592_r_def
        end subroutine do_something
    end module my_mod
    ''')
    call = psyir.walk(Call)[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans.validate(call)


def test_validate_rejects_local_data_access_in_sub_call(fortran_reader,
                                                        monkeypatch):
    '''
    Test that validation catches an unsupported access to local module state
    when it occurs down the call stack from the target kernel.

    '''
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        implicit none
        integer, private :: some_state
        contains
        subroutine compute_cv_code()
            real :: a
            call do_something()
        end subroutine compute_cv_code
        subroutine do_something()
          some_state = 1
        end subroutine do_something
    end module my_mod
    ''')
    _, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                           idx=0, dist_mem=False)
    schedule = invoke.schedule
    kern_call = schedule.walk(Kern)[1]

    # Manually set the kernel to the desired problematic code
    routine = psyir.walk(Routine)[0]
    assert routine.symbol.name == "compute_cv_code"
    monkeypatch.setattr(kern_call, "_schedules", [routine])

    inline_trans = CopyRoutineToLocalContainerTrans()
    with pytest.raises(TransformationError) as err:
        inline_trans.validate(kern_call)
    assert ("apply CopyRoutineToLocalContainerTrans to routine "
            "'compute_cv_code->do_something' because: " in str(err.value))
    assert ("routine 'do_something' contains accesses to 'some_state' which "
            "is declared" in str(err.value))

    # Repeat the test but for the case where the routine at the bottom of
    # the stack has a static symbol (which might therefore accumulate state
    # from calls other than the one we are looking at).
    do_something = psyir.walk(Routine)[1]
    assert do_something.symbol.name == "do_something"
    # Remove the assignment to the module variable
    do_something[0].detach()
    # Add a static symbol
    do_something.symbol_table.add(
        DataSymbol("trouble", ScalarType.integer_type(),
                   interface=StaticInterface()))
    with pytest.raises(TransformationError) as err:
        inline_trans.validate(kern_call)
    assert ("->do_something' because it contains static data symbol(s): "
            "'trouble'" in str(err.value))


def test_validate_fail_to_get_psyir(fortran_reader, config_instance):
    '''
    Test that the validate() method raises the expected error if the
    PSyIR for the called routine cannot be found.

    '''
    # Ensure no include paths are set.
    config_instance.include_paths = []
    intrans = CopyRoutineToLocalContainerTrans()
    code = '''\
    module a_mod
      use my_mod
      use other_mod
    contains
      subroutine a_sub()
        real, dimension(10) :: a
        call my_sub(a)
      end subroutine a_sub
    end module a_mod
    '''
    psyir = fortran_reader.psyir_from_source(code)
    call = psyir.walk(Call)[0]
    with pytest.raises(TransformationError) as err:
        intrans.validate(call)
    assert ("failed to retrieve PSyIR for routine 'my_sub' due to: Failed to "
            "find the source code of the unresolved routine 'my_sub'. It may "
            "be being brought into scope from one of ['my_mod', "
            "'other_mod']." in str(err.value))


def test_validate_nested_scopes(fortran_reader, monkeypatch):
    '''
    Test that validate() works correctly when two symbols in nested scopes
    have a name clash.

    TODO #2424 - this xfails at the moment because VariablesAccessMap does not
    support nested scopes.

    '''
    _, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                           idx=0, dist_mem=False)
    schedule = invoke.schedule
    kern_call = schedule.children[1].loop_body[0].loop_body[0]

    # Manually set the kernel to the desired problematic code
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod
        contains
        subroutine compute_cv_code()
            integer :: i
            do i = 1, 10
              a(i) = i
            end do
        end subroutine compute_cv_code
    end module my_mod
    ''')
    routine = psyir.walk(Routine)[0]
    # Move the definition of 'a' into the table associated with the loop.
    sym = routine.symbol_table.lookup("a")
    routine[0].loop_body.symbol_table.add(sym)
    del routine.symbol_table._symbols["a"]
    # Put a new, different symbol (with the same name) into the table of the
    # parent Container.
    routine.parent.scope.symbol_table.add(
        DataSymbol("a", ScalarType.real_type()))
    monkeypatch.setattr(kern_call, "_schedules", [routine])

    # The transformation should succeed (because the symbol named 'a' is
    # actually local to the routine. However, the dependence analysis thinks it
    # clashes with the symbol of the same name in the module scope.
    intrans = CopyRoutineToLocalContainerTrans()
    try:
        intrans.validate(kern_call)
    except TransformationError:
        pytest.xfail(reason="TODO #2424 - VariablesAccessMap does not support"
                     " nested scopes")


@pytest.mark.usefixtures("clear_module_manager_instance")
def test_module_inline_apply_transformation(tmpdir):
    ''' Test that we can successfully inline a basic kernel subroutine
    routine into the PSy layer module using a transformation '''
    psy, invoke = get_invoke("single_invoke_three_kernels.f90", "gocean",
                             idx=0, dist_mem=False)
    schedule = invoke.schedule

    # Apply the inline transformation
    kern_call = schedule.children[1].loop_body[0].loop_body[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans.apply(kern_call)

    # The new inlined routine must now exist and be private.
    routine_sym = kern_call.ancestor(Container).symbol_table.lookup(
        "compute_cv_code_inlined_")
    assert routine_sym
    assert routine_sym.visibility == Symbol.Visibility.PRIVATE
    assert (kern_call.ancestor(Container).children[1].name ==
            "compute_cv_code_inlined_")
    assert (kern_call.ancestor(Container).symbol_table.
            lookup("compute_cv_code_inlined_").is_modulevar)

    # Generate the code
    code = str(psy.gen).lower()
    assert 'subroutine compute_cv_code_inlined_(i, j, cv, p, v)' in code

    # The import for the original Kern is unchanged
    assert 'use compute_cv_mod, only : compute_cv_code\n' in code

    # Do the check again because repeating the call resets some aspects and we
    # need to see if the second call still works as expected
    gen = str(psy.gen)
    assert 'subroutine compute_cv_code_inlined_(i, j, cv, p, v)' in gen
    assert 'use compute_cv_mod, only : compute_cv_code\n' in gen
    assert gen.count("subroutine compute_cv_code_inlined_(") == 1

    # And it is valid code
    assert GOceanBuild(tmpdir).code_compiles(psy)


@pytest.mark.parametrize("do_all", [True, False])
def test_module_inline_apply_kernel_in_multiple_invokes(tmpdir, do_all):
    ''' Check that module-inline works as expected when the same kernel
    is provided in different invokes'''
    # Use LFRic example with the kernel 'testkern_qr_mod' repeated once in
    # the first invoke and 3 times in the second invoke.
    psy, _ = get_invoke("3.1_multi_functions_multi_invokes.f90", "lfric",
                        idx=0, dist_mem=False)

    # By default the kernel is imported just once (in the outer container)
    gen = str(psy.gen)
    assert gen.count("use testkern_qr_mod, only : testkern_qr_code") == 1
    assert gen.count("end subroutine testkern_qr_code") == 0

    # Module inline kernel in the first invoke
    mod_inline_trans = CopyRoutineToLocalContainerTrans()
    artrans = ACCRoutineTrans()
    schedule1 = psy.invokes.invoke_list[0].schedule
    for coded_kern in schedule1.walk(CodedKern):
        if coded_kern.name == "testkern_qr_code":
            mod_inline_trans.apply(coded_kern, update_all=do_all)
            artrans.apply(coded_kern)
            break
    gen = str(psy.gen)
    assert gen.count("end subroutine testkern_qr_code_inlined_") == 1

    # After this, the other calls should still be to the original kernel.
    # Transform these next (and check that there are three of them).
    if not do_all:
        schedule1 = psy.invokes.invoke_list[1].schedule
        count = 0
        for coded_kern in schedule1.walk(CodedKern):
            if coded_kern.name == "testkern_qr_code":
                count += 1
                mod_inline_trans.apply(coded_kern, update_all=do_all)
        assert count == 3
        gen = str(psy.gen)
    # After this, the imports remain unchanged and all four calls are now
    # to either separate, inlined versions of the routine or just a single
    # inlined version (if do_all is True).
    assert gen.count("use testkern_qr_mod, only : testkern_qr_code\n") == 1
    assert gen.count("call testkern_qr_code_inlined_") == 4
    if do_all:
        assert gen.count("end subroutine testkern_qr_code_inlined") == 1
    else:
        assert gen.count("end subroutine testkern_qr_code_inlined") == 4

    # And it is valid code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_module_inline_apply_polymorphic_kernel_in_multiple_invokes(tmpdir):
    ''' Check that module-inline works as expected when the same, polymorphic,
    kernel is provided in different invokes and is transformed after being
    inlined. '''
    psy, _ = get_invoke("3.5_multi_polymorphic_kernels_multi_invokes.f90",
                        "lfric", idx=0, dist_mem=False)

    # Module inline kernel in invoke 1
    mod_inline_trans = CopyRoutineToLocalContainerTrans()
    artrans = ACCRoutineTrans()
    schedule1 = psy.invokes.invoke_list[0].schedule
    for coded_kern in schedule1.walk(CodedKern):
        if coded_kern.name == "mixed_code":
            mod_inline_trans.apply(coded_kern, update_all=False)
            # Transform that kernel. We have to use 'force' as it contains
            # a CodeBlock.
            artrans.apply(coded_kern, options={"force": True})
    output = str(psy.gen).lower()
    assert "subroutine mixed_code_32_inlined_" in output
    assert output.count("!$acc routine seq") == 2
    assert "subroutine mixed_code_64_inlined_" in output
    assert "call mixed_code_inlined_" in output
    # We've only module-inlined one instance so the other calls to that same
    # Kernel should use the original version.
    assert "mixed_kernel_mod" in output
    assert output.count("call mixed_code(") == 1
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_module_inline_apply_with_sub_use(tmpdir):
    ''' Test that we can module inline a kernel subroutine which
    contains a use statement'''
    psy, invoke = get_invoke("single_invoke_scalar_int_arg.f90", "gocean",
                             idx=0, dist_mem=False)
    schedule = invoke.schedule
    kern_call = schedule.children[0].loop_body[0].loop_body[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans.apply(kern_call)
    gen = str(psy.gen)
    # check that the subroutine has been inlined
    assert 'subroutine bc_ssh_code_inlined_(ji, jj, istep, ssha, tmask)' in gen
    # check that the use within the subroutine exists
    assert 'use grid_mod' in gen
    # check that the associated psy use does not exist
    assert 'use bc_ssh_mod' not in gen
    assert GOceanBuild(tmpdir).code_compiles(psy)


def test_module_inline_apply_same_kernel(tmpdir):
    '''Tests that correct results are obtained when an invoke that uses
    the same kernel subroutine more than once has that kernel
    inlined'''
    psy, invoke = get_invoke("test14_module_inline_same_kernel.f90",
                             "gocean", idx=0)
    schedule = invoke.schedule
    kern_calls = schedule.coded_kernels()
    inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans.apply(kern_calls[0], update_all=False)
    gen = str(psy.gen)
    # check that the subroutine has been inlined
    assert 'subroutine compute_cu_code_inlined_(' in gen
    # check that the associated "use" is unchanged
    assert 'use compute_cu_mod' in gen
    # check that the subroutine has only been inlined once
    count = count_lines(gen, "subroutine compute_cu_code_inlined_(")
    assert count == 1, "Expecting subroutine to be inlined once"
    assert GOceanBuild(tmpdir).code_compiles(psy)
    # Calling the transformation on a second call to the same kernel
    # should create a new, private copy of the routine.
    inline_trans.apply(kern_calls[1])
    gen2 = str(psy.gen)
    assert 'subroutine compute_cu_code_inlined__1(' in gen2
    assert GOceanBuild(tmpdir).code_compiles(psy)


def test_module_inline_apply_bring_in_non_local_symbols(
        fortran_reader, fortran_writer):
    ''' Test that when the inlined routine uses non local symbols, it brings
    them inside the subroutine when feasible. '''

    inline_trans = CopyRoutineToLocalContainerTrans()

    # Bring all imports when we can't guarantee where symbols come from
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1
        use external_mod2
        use not_needed, only: not_used
        implicit none
        contains
        subroutine code()
            a = b + c
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, _ = inline_trans._prepare_code_to_inline(
        [routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod1" in result
    assert "use external_mod2" in result
    assert "not_needed" not in result
    assert "not_used" not in result

    # Also if they are imports with 'only' and '=>' keywords
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1, only: a
        use external_mod2, only: b => var1, c => var2
        use not_needed, only: not_used
        implicit none
        contains
        subroutine code()
            a = b + c
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, new_interfaces = inline_trans._prepare_code_to_inline(
        [routine])
    assert new_interfaces == {}
    result = fortran_writer(new_routines[0])
    assert "use external_mod1, only : a" in result
    assert "use external_mod2, only : b=>var1, c=>var2" in result
    assert "not_needed" not in result
    assert "not_used" not in result

    # Same but now with some pre-existing module clashes
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1, only: a
        use external_mod2, only: b => var1, c => var2
        use not_needed, only: not_used
        implicit none
        contains
        subroutine code()
             use external_mod1, only : d
             use external_mod2, only : var1
            a = b + c
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod1, only : a, d" in result
    assert "use external_mod2, only : b=>var1, c=>var2, var1" in result
    assert "not_needed" not in result
    assert "not_used" not in result

    # Also, if they are in datatype precision expressions
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1, only: r_def
        use external_mod2, only: kind_multiplier
        use external_mod3, only: init_val
        use external_mod4, only: my_user_type
        use not_needed
        implicit none
        contains
        subroutine code()
            real(kind=r_def*kind_multiplier) :: a,b = init_val
            type(my_user_type) :: x
            a = b + x%data
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    # The code_to_inline will contain the needed module imports, but
    # will ignore the non-used imports
    assert "use external_mod1, only : r_def" in result
    assert "use external_mod2, only : kind_multiplier" in result
    assert "use external_mod3, only : init_val" in result
    assert "use external_mod4, only : my_user_type" in result
    assert "use not_needed" not in result

    # Also, if they are literal precision expressions
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1, only: r_def
        use not_needed
        implicit none
        contains
        subroutine code()
            real :: a,b
            a = b + 1.0_r_def
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod1, only : r_def" in result
    assert "use not_needed" not in result
    assert "1.0_r_def" in result

    # Also, if they are routine names
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1, only: my_sub
        implicit none
        contains
        subroutine code()
            real :: a
            call random_number(a) !intrinsic
            call my_sub(a)
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod1, only : my_sub" in result

    # Also, if they are inside CodeBlocks
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1, only: a, b
        implicit none
        contains
        subroutine code()
            write(*,*) a + b
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod1, only : a, b" in result

    # Check that symbol shadowing is respected (in this example
    # only 'c' must be brought into the subroutine)
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod1, only: a,b,c
        use not_needed
        implicit none
        contains
        subroutine code()
            real :: a,b
            a = b + c
        end subroutine code
    end module my_mod
    ''')

    routine = psyir.walk(Routine)[0]
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod1, only : c" in result


def test_prepare_code_to_inline_import_to_wildcard(fortran_reader,
                                                   fortran_writer):
    '''Local module import should be promoted to a wildcard import.

    TODO #3144 - this is unsafe as e.g. `code` may define a Symbol
    which shadows another one from `external_mod`.

    '''
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod
        contains
        subroutine code()
            use external_mod, only : r_def
            real(kind=r_def) :: a
            a = another_unresolved + 1
        end subroutine code
    end module my_mod
    ''')
    routine = psyir.walk(Routine)[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod\n" in result
    assert "use external_mod, only : r_def" not in result


def test_prepare_code_to_inline_routine_refs(fortran_reader, fortran_writer):
    '''Routine References (in Calls) are also brought into the subroutine.'''
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
        use external_mod, only: a
        contains
        subroutine code()
            call a()
        end subroutine code
    end module my_mod
    ''')
    routine = psyir.walk(Routine)[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    new_routines, _ = inline_trans._prepare_code_to_inline([routine])
    result = fortran_writer(new_routines[0])
    assert "use external_mod, only : a" in result


def test_prepare_code_to_inline_call_to_interface(fortran_reader,
                                                  fortran_writer):
    '''
    Test the result of _prepare_code_to_inline when the target
    contains calls to interfaces.
    '''
    psyir = fortran_reader.psyir_from_source('''
    module my_mod
      use another_mod, only: sub3, sub4
      implicit none
      interface an_interface
        module procedure sub1, sub2
      end interface
      ! An interface to routines defined in an external module
      interface a_2nd_interface
        procedure sub3, sub4
      end interface
    contains
      subroutine code()
        ! Subroutine body containing two calls to the interface defined
        ! within the Container.
        call an_interface(1)
        call an_interface(1.0)
      end subroutine code
      subroutine sub1(iarg)
        integer, intent(in) :: iarg
      end subroutine sub1
      subroutine sub2(rarg)
        real, intent(in) :: rarg
        call a_2nd_interface(rarg)
      end subroutine sub2
    end module my_mod
    ''')
    routine = psyir.walk(Routine)[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    new_routines, interfaces = inline_trans._prepare_code_to_inline([routine])
    assert len(new_routines) == 3
    assert sorted(list(interfaces.keys())) == ["a_2nd_interface",
                                               "an_interface"]
    assert interfaces["an_interface"] == ["sub1", "sub2"]
    assert interfaces["a_2nd_interface"] == ["sub3", "sub4"]


def test_module_inline_lfric(tmpdir, annexed, dist_mem):
    '''Tests that correct results are obtained when a kernel is inlined
    into the psy-layer in the LFRic API.

    '''
    psy, invoke = get_invoke("4.6_multikernel_invokes.f90", "lfric",
                             name="invoke_0", dist_mem=dist_mem)
    kern_call = invoke.schedule.walk(CodedKern)[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans.apply(kern_call)
    gen = str(psy.gen)
    # check that the subroutine has been inlined
    assert 'subroutine ru_code_inlined_(' in gen
    # check that the associated psy "use" is still present
    assert 'use ru_kernel_mod' in gen
    # Check that we can subsequently transform the inlined kernel.
    omptrans = OMPDeclareTargetTrans()
    omptrans.apply(kern_call)
    gen = str(psy.gen).lower()
    assert "omp declare target" in gen
    # And it is valid code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_module_inline_lfric_kern_local_call(tmp_path, annexed, dist_mem):
    '''
    Test that we correctly copy in a kernel plus all the local (to its
    originating module) routines that it calls.

    '''
    psy, invoke = get_invoke("1.15.1_invoke_kern_with_local_call.f90", "lfric",
                             dist_mem=dist_mem, idx=0)
    kern_call = invoke.schedule.walk(CodedKern)[0]
    mod_inline_trans = CopyRoutineToLocalContainerTrans()
    mod_inline_trans.apply(kern_call)
    gen = str(psy.gen)
    # Import for call to external routine.
    assert "use coord_transform_mod, only : xyz2llr" in gen
    # Kernel copied in and renamed.
    assert "subroutine testkern_with_local_call_code_inlined_(" in gen
    # The routines that it calls have been copied in and renamed.
    assert "subroutine a_local_routine_inlined_(" in gen
    assert "subroutine local1_inlined_(" in gen
    assert "subroutine local2_inlined_(" in gen
    # An interface called from down the stack is copied in too.
    assert "interface a_local_polymorph_inlined_" in gen
    # Calls have been updated.
    assert "call a_local_routine_inlined_(" in gen
    assert "call a_local_routine(" not in gen
    assert "call a_local_polymorph_inlined_(" in gen
    assert "call a_local_polymorph(" not in gen
    assert "call local1_inlined_(" in gen
    assert "call local1(" not in gen
    # Multiple calls to the same routine shouldn't result in repeated
    # renaming.
    assert "inlined_inlined" not in gen
    assert LFRicBuild(tmp_path).code_compiles(psy)


@pytest.mark.parametrize("do_all", [True, False])
def test_module_inline_with_interfaces(tmpdir, do_all):
    ''' Test the module-inlining when the kernel points to an interface, we
    use an LFRic mixed-precision kernel as an example of this.

    '''
    psy, invoke = get_invoke("26.8_mixed_precision_args.f90", "lfric",
                             name="invoke_0", dist_mem=False)
    kern_calls = invoke.schedule.walk(CodedKern)
    inline_trans = CopyRoutineToLocalContainerTrans()
    inline_trans.apply(kern_calls[0], update_all=do_all)
    sym = kern_calls[0].scope.symbol_table.lookup("mixed_code_inlined_")
    # Check that the interface symbol is declared and is private.
    assert isinstance(sym, GenericInterfaceSymbol)
    assert sym.visibility == Symbol.Visibility.PRIVATE
    # Check that module-inlining the second kernel call (which is to the
    # same interface) doesn't break anything.
    inline_trans.apply(kern_calls[1], update_all=do_all)
    gen = str(psy.gen).lower()
    # Both the caller and the callee are in the file and use the interface
    # name.
    assert "call mixed_code_inlined_(" in gen
    assert "call mixed_code_32" not in gen
    assert "call mixed_code_64" not in gen
    assert "interface mixed_code_inlined_" in gen
    assert "subroutine mixed_code_64_inlined_(" in gen
    assert "subroutine mixed_code_32_inlined_(" in gen

    # And it is valid code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_module_inline_with_renamed_import(monkeypatch,
                                           fortran_reader,
                                           fortran_writer):
    '''Test module-inlining when the target routine is
    use-associated to a different name in the caller scope.

    '''
    # Create the module containing the subroutine definition, write it to
    # file and set the search path so that PSyclone can find it.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
    contains
      subroutine my_sub(arg)
        real*8, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
    end module my_mod
    ''')
    intrans = CopyRoutineToLocalContainerTrans()
    code = '''\
    program my_prog
      implicit none
      use my_mod, only: local_name=>my_sub
      real*4, dimension(10) :: var
      call local_name(var)
    end program my_prog'''
    psyir = fortran_reader.psyir_from_source(code)
    intrans.apply(psyir.walk(Call)[0])
    result = fortran_writer(psyir)
    assert "call my_sub_inlined_(var)" in result
    assert "subroutine my_sub_inlined_(arg)" in result


def test_module_inline_interface_with_renamed_import(monkeypatch,
                                                     fortran_reader,
                                                     fortran_writer):
    '''Test module-inlining when the target routine is an interface that is
    use-associated to a different name in the caller scope.

    '''
    # Create the module containing the subroutine definition, write it to
    # file and set the search path so that PSyclone can find it.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
      interface my_interface
        module procedure :: my_sub, my_other_sub
      end interface my_interface
    contains
      subroutine my_sub(arg)
        real*8, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
      subroutine my_other_sub(arg)
        real*4, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_other_sub
      subroutine indirect_interface()
        real*8, dimension(10) :: var
        call my_interface(var)
      end subroutine indirect_interface
    end module my_mod
    ''')
    intrans = CopyRoutineToLocalContainerTrans()
    # No parent module in which to insert interface definition.
    code = '''\
    program my_prog
      implicit none
      use my_mod, only: local_name=>my_interface, indirect_interface
      real*4, dimension(10) :: var
      call local_name(var)
      call indirect_interface()
    end program my_prog'''
    psyir = fortran_reader.psyir_from_source(code)
    calls = psyir.walk(Call)
    with pytest.raises(TransformationError) as err:
        intrans.validate(calls[0])
    assert ("Cannot copy the target of the call to 'local_name' since it is a "
            "polymorphic routine" in str(err.value))
    # Repeat for when the call to the interface is down the call stack.
    with pytest.raises(TransformationError,
                       match=("because it is an interface and the call-site "
                              "lacks a module to which it could be added")):
        intrans.validate(calls[1])
    code = '''\
    module second_mod
    contains
      subroutine doit()
        implicit none
        use my_mod, only: local_name=>my_interface
        real*4, dimension(10) :: var
        call local_name(var)
      end subroutine doit
    end module second_mod'''
    psyir = fortran_reader.psyir_from_source(code)
    intrans.apply(psyir.walk(Call)[0])
    result = fortran_writer(psyir)
    assert "interface my_interface_inlined_" in result
    assert "call my_interface_inlined_(var)" in result
    assert "subroutine my_sub_inlined_(arg)" in result


@pytest.mark.parametrize(
    "mod_use, sub_use",
    [("use my_mod, only: my_sub, my_other_sub, my_interface", ""),
     ("", "use my_mod, only: my_sub, my_other_sub, my_interface"),
     ("use my_mod, only: my_sub, my_other_sub, my_interface",
      "use my_mod, only: my_sub, my_other_sub, my_interface")])
@pytest.mark.usefixtures("clear_module_manager_instance")
def test_psyir_mod_inline(fortran_reader, fortran_writer, tmpdir,
                          monkeypatch, mod_use, sub_use):
    '''
    Test module inlining a subroutine in generic PSyIR when the Call is
    within a Routine in a Container.

    '''
    intrans = CopyRoutineToLocalContainerTrans()
    code = f'''\
    module a_mod
      {mod_use}
    contains
      subroutine a_sub()
        {sub_use}
        real*8, dimension(10) :: a
        real*4, dimension(10) :: b
        call my_sub(a)
        call my_other_sub(b)
        call my_interface(b)
      end subroutine a_sub
    end module a_mod
    '''
    # Create the module containing the subroutine definition, write it to
    # file and set the search path so that PSyclone can find it.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
      interface my_interface
        module procedure :: my_sub, my_other_sub
      end interface my_interface
    contains
      subroutine my_sub(arg)
        real*8, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
      subroutine my_other_sub(arg)
        real*4, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_other_sub
    end module my_mod
    ''')
    psyir = fortran_reader.psyir_from_source(code)
    container = psyir.children[0]
    calls = psyir.walk(Call)
    intrans.apply(calls[0])
    routines = container.walk(Routine)
    assert len(routines) == 2
    assert routines[0].name in ["a_sub", "my_sub_inlined_"]
    assert routines[1].name in ["a_sub", "my_sub_inlined_"]
    # Local copy of routine must be private and in Container symbol table.
    rsym = container.symbol_table.lookup("my_sub_inlined_")
    assert rsym.visibility == Symbol.Visibility.PRIVATE
    output = fortran_writer(psyir)
    assert "subroutine a_sub" in output
    assert "subroutine my_sub_inlined_" in output
    # USE statement left unchanged (for safety).
    assert "use my_mod, only : my_interface, my_other_sub, my_sub\n" in output

    # Module inline the target of the second call.
    intrans.apply(calls[1])
    # Local copy of routine must be private and in Container symbol table.
    rsym = container.symbol_table.lookup("my_other_sub_inlined_")
    assert rsym.visibility == Symbol.Visibility.PRIVATE
    output = fortran_writer(psyir)
    # USE statement should still be unmodified.
    assert "use my_mod, only : my_interface, my_other_sub, my_sub\n" in output

    # Finally, inline the call to the interface.
    intrans.apply(calls[2])
    routines = container.walk(Routine)
    output = fortran_writer(psyir)
    assert "use my_mod, only : my_interface, my_other_sub, my_sub\n" in output
    assert "subroutine my_other_sub_inlined_" in output
    assert "interface my_interface_inlined_" in output
    # Check that the calls themselves are unaffected.
    assert "call my_sub_inlined_(a)" in output
    assert "call my_other_sub_inlined_(b)" in output
    assert "call my_interface_inlined_(b)" in output
    # The USE statement is left for safety but is actually not required so
    # remove it to permit compilation check.
    to_build = output.replace(
        "use my_mod, only : my_interface, my_other_sub, my_sub\n", "")
    assert Compile(tmpdir).string_compiles(to_build)


@pytest.mark.usefixtures("clear_module_manager_instance")
def test_mod_inline_no_container(fortran_reader, fortran_writer, tmpdir,
                                 monkeypatch):
    '''
    Test that the transformation works when the Call is within a Program (i.e.
    without an enclosing module).

    '''
    # Create the module containing the subroutine definition and add it to the
    # ModuleManager.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
    contains
      subroutine my_sub(arg)
        real, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
    end module my_mod
    ''')

    intrans = CopyRoutineToLocalContainerTrans()
    code = '''\
    program my_prog
      use my_mod, only: my_sub
      real, dimension(10) :: a
      call my_sub(a)
    end program my_prog
    '''
    prog_psyir = fortran_reader.psyir_from_source(code)
    assert len(prog_psyir.children) == 1
    call = prog_psyir.walk(Call)[0]

    intrans.apply(call)

    assert len(prog_psyir.children) == 2
    assert set(child.name for child
               in prog_psyir.children) == {"my_sub_inlined_", "my_prog"}
    output = fortran_writer(prog_psyir)

    # The original import is unchanged
    assert "use my_mod, only : my_sub" in output
    # but we remove it so that we can check compilation
    # TODO #3142 - we also have to manually add an `external` statement as
    # we want to run the compilation tests with a flag that rejects procedures
    # with an implicit interface.
    fixed = output.replace("use my_mod, only : my_sub\n",
                           "external :: my_sub_inlined_\n")

    assert Compile(tmpdir).string_compiles(fixed)


@pytest.mark.usefixtures("clear_module_manager_instance")
def test_mod_inline_from_wildcard_import(fortran_reader, fortran_writer,
                                         monkeypatch, tmp_path):
    '''
    Test that we can perform module inlining for the case where the routine
    is accessed via a wildcard import.

    '''
    # Create the module containing the subroutine definition, write it to
    # file and set the search path so that PSyclone can find it.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
    contains
      subroutine my_sub(arg)
        real, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
    end module my_mod
    ''')

    intrans = CopyRoutineToLocalContainerTrans()
    code = '''\
    program my_prog
      use my_mod
      integer :: old_my_sub
      real, dimension(10) :: a, b
      call my_sub(a)
      call my_sub(b)
    end program my_prog
    '''
    prog_psyir = fortran_reader.psyir_from_source(code)
    # Manually update the interface to `my_sub` so that we find it (since
    # searching through wildcard imports is disabled.)
    prog = prog_psyir.walk(Routine)[0]
    csym = prog.symbol_table.lookup("my_mod")
    prog.symbol_table.lookup("my_sub").interface = ImportInterface(csym)
    calls = prog_psyir.walk(Call)
    intrans.apply(calls[0], update_all=False)
    output = fortran_writer(prog_psyir)
    # Wildcard import is preserved
    assert "use my_mod\n" in output
    assert "call my_sub_inlined_" in output
    assert ('''end program my_prog
subroutine my_sub_inlined_(arg)''' in output)
    new_calls = prog_psyir.walk(Call)
    assert new_calls[0].routine.symbol is not new_calls[1].routine.symbol
    # Apply the transformation to the second call.
    intrans.apply(calls[1], update_all=False)
    output = fortran_writer(prog_psyir)
    assert "subroutine my_sub_inlined__1" in output
    assert "call my_sub_inlined__1(" in output
    # Remove the use statement so we can test compilation.
    # TODO #3142 - we also have to manually add an `external` statement as
    # we want to run the compilation tests with a flag that rejects procedures
    # with an implicit interface.
    fixed = output.replace("use my_mod\n",
                           "external :: my_sub_inlined_, my_sub_inlined__1\n")
    assert Compile(tmp_path).string_compiles(fixed)


def test_inline_of_shadowed_import(tmp_path, monkeypatch, fortran_reader,
                                   fortran_writer):
    '''
    Test that Symbols are managed correctly when doing a module import for a
    call in one subroutine when there is a separate import and call in a second
    routine.

    '''
    # Create the module containing the subroutine definition.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
    contains
      subroutine my_sub(arg)
        real, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
    end module my_mod
    ''')

    intrans = CopyRoutineToLocalContainerTrans()
    code = '''\
    module this_mod
      implicit none
      use my_mod, only: my_sub
    contains
      subroutine do_it()
        use my_mod
        integer :: old_my_sub
        real, dimension(10) :: a
        call my_sub(a)
      end subroutine do_it
      subroutine and_again()
        use my_mod, only: my_sub
        real, dimension(10) :: b
        call my_sub(b)
      end subroutine and_again
    end module this_mod
    '''
    prog_psyir = fortran_reader.psyir_from_source(code)
    container = prog_psyir.children[0]
    do_it = container.find_routine_psyir("do_it")
    # Workaround the fact that we don't follow wildcard imports.
    csym = do_it.symbol_table.lookup("my_mod")
    do_it.symbol_table.lookup("my_sub").interface = ImportInterface(csym)
    calls = prog_psyir.walk(Call)
    intrans.apply(calls[0], update_all=False)
    assert (do_it.walk(Call)[0].routine.symbol is
            container.symbol_table.lookup("my_sub_inlined_"))
    # Call in second subroutine still refers to imported Symbol in local table.
    again = container.find_routine_psyir("and_again")
    assert (again.walk(Call)[0].routine.symbol is
            again.symbol_table.lookup("my_sub", scope_limit=again))
    # Apply the transformation to the call in the second routine.
    intrans.apply(calls[1], update_all=False)
    # Now it should refer to another top-level, inlined RoutineSymbol.
    assert calls[1].routine.symbol is container.symbol_table.lookup(
        "my_sub_inlined__1")
    # ContainerSymbol should still be present.
    assert "my_mod" in again.symbol_table
    assert len(container.walk(Routine)) == 4
    # Cannot compile this because we still have a wildcard import from my_mod
    # in 'do_it'.
    output = fortran_writer(prog_psyir)
    # Use statement left unchanged.
    assert "use my_mod\n" in output
    # The use statements are no longer required so remove them so that we
    # can test compilation.
    output2 = re.sub(r"^\s*use my_mod.*$", "", output, flags=re.M)
    assert Compile(tmp_path).string_compiles(output2)


def test_mod_inline_all_calls_updated(monkeypatch, fortran_reader):
    '''
    Check that all Calls to a RoutineSymbol in scope at the Container level
    are updated by the transformation.

    '''
    # Create the module containing the subroutine definition.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
    contains
      subroutine my_sub(arg)
        real, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
    end module my_mod
    ''')

    intrans = CopyRoutineToLocalContainerTrans()
    # The named import of the routine ensures the RoutineSymbol is in
    # the table of the Container.
    code = '''\
    module this_mod
      use my_mod, only: my_sub
    contains
      subroutine do_it()
        real, dimension(10) :: a
        call my_sub(a)
      end subroutine do_it
      subroutine and_again()
        real, dimension(10) :: b
        call my_sub(b)
      end subroutine and_again
    end module this_mod
    '''
    psyir = fortran_reader.psyir_from_source(code)
    container = psyir.children[0]
    calls = container.walk(Call)
    rt_sym0 = container.symbol_table.lookup("my_sub")
    for call in calls:
        assert call.routine.symbol is rt_sym0
    intrans.apply(calls[0], update_all=False)
    # All calls previously referenced the same symbol but now the first one
    # references the new one.
    rt_sym1 = container.symbol_table.lookup("my_sub_inlined_")
    assert rt_sym0 is not rt_sym1
    assert calls[0].routine.symbol is rt_sym1
    for call in calls[1:]:
        assert call.routine.symbol is rt_sym0


def test_mod_inline_unresolved_sym_in_container(monkeypatch, fortran_reader):
    '''
    Test that module inlining proceeds successfully when the parent
    Container happens to contain an unresolved RoutineSymbol representing
    the target Routine. In the usual scheme of things this should never
    happen as the frontend will put an unresolved Symbol in the table that
    is most local to its use.

    '''
    # Create the module containing the subroutine definition.
    make_external_module(monkeypatch, fortran_reader, "my_mod",
                         '''\
    module my_mod
    contains
      subroutine my_sub(arg)
        real, dimension(10), intent(inout) :: arg
        arg(1:10) = 1.0
      end subroutine my_sub
    end module my_mod
    ''')

    intrans = CopyRoutineToLocalContainerTrans()
    code = '''\
    module this_mod
      use my_mod
    contains
      subroutine do_it()
        use my_mod
        integer :: old_my_sub
        real, dimension(10) :: a
        call my_sub(a)
      end subroutine do_it
    end module this_mod
    '''
    psyir = fortran_reader.psyir_from_source(code)
    container = psyir.children[0]
    # As explained above, we wouldn't normally have an unresolved Symbol for
    # the Routine in the Container scope in this situation so we artificially
    # add one.
    container.symbol_table.new_symbol("my_sub", symbol_type=RoutineSymbol,
                                      interface=UnresolvedInterface())
    calls = container.walk(Call)
    # Workaround the fact that we don't follow wildcard imports by updating
    # the interface of the RoutineSymbol that is the target of the call.
    rsym = calls[0].scope.symbol_table.lookup("my_sub")
    csym = calls[0].scope.symbol_table.lookup("my_mod")
    rsym.interface = ImportInterface(csym)
    intrans.apply(calls[0])
    new_rt = container.symbol_table.lookup("my_sub_inlined_")
    assert not (new_rt.is_import or new_rt.is_unresolved)


def test_mod_inline_procedure_references(fortran_reader, fortran_writer):
    '''
    Test that we refuse to module inline when we have references to procedures
    being passed as arguments.

    '''
    code = '''\
module funint
  abstract interface
     real function f1var(x)
       real, intent(in) :: x
     end function f1var
  end interface
end module funint
module middle
  use funint
contains
  subroutine eval(fun,fval) ! sets fval = fun(Pi)
    procedure(f1var) :: fun
    real, intent(out) :: fval
    real :: x
    x = acos(-1.0)
    fval=fun(x)
  end subroutine eval
end module middle

module showGenIntf
contains
  real function f1a(x) ! returns square of argument
    real, intent(in) :: x
    f1a=x*x
  end function f1a
  real function f1b(x) ! returns cube of argument
    real, intent(in) :: x
    f1b=x*x*x
  end function f1b
  subroutine doit()
    use middle, only: eval
    real :: yvala,yvalb
    call eval(f1a,yvala)
    call eval(f1b,yvalb)
    write(*,*)' For x = Pi, f1a(x) = ',yvala,', f1b(x) = ',yvalb
  end subroutine doit
end module showGenIntf
'''
    psyir = fortran_reader.psyir_from_source(code)
    container = psyir.walk(Container)[-1]
    routines = container.walk(Routine)
    call = routines[-1].walk(Call)[0]
    intrans = CopyRoutineToLocalContainerTrans()
    with pytest.raises(TransformationError,
                       match=("routine 'eval' contains accesses to 'fun' "
                              "which is of UnsupportedFortranType")):
        intrans.apply(call)


def test_mod_inline_shared_wildcard_import(monkeypatch, tmp_path,
                                           clear_module_manager_instance):
    '''
    Check that symbols are resolved correctly when module inlining, provided
    the frontend is told to chase the imports.

    '''
    with open(tmp_path / "ice_params.f90", "w") as ffile:
        ffile.write('''\
    module ice_params
      real, parameter :: eps20 = 1.023
    end module ice_params''')
    # Create the module containing the subroutine definition that accesses
    # eps20.
    with open(tmp_path / "my_mod.f90", "w") as ffile:
        ffile.write('''\
    module my_mod
      use ice_params
      use not_found
    contains
      subroutine my_sub(arg)
        real, dimension(10), intent(inout) :: arg
        arg(1:10) = eps20
      end subroutine my_sub
    end module my_mod
    ''')
    code = '''\
    module this_mod
      use ice_params
      use my_mod
    contains
      subroutine do_it()
        real, dimension(10) :: a
        ! When finding the routine to inline, the frontend will chase the
        ! imports from "ice_params" and "my_mod" and therefore eps20
        ! should be resolved.
        a(:) = eps20
        call my_sub(a)
      end subroutine do_it
    end module this_mod'''
    # Tell the ModuleManager to chase imports from specific modules.
    ModuleManager.get().resolve_indirect_imports = ["ice_params", "my_mod"]
    ModuleManager.get().add_search_path(tmp_path)
    reader = FortranReader(resolve_modules=["ice_params", "my_mod"])
    psyir = reader.psyir_from_source(code)
    container = psyir.children[0]
    calls = container.walk(Call)
    intrans = CopyRoutineToLocalContainerTrans()
    intrans.apply(calls[-1])
    # Check that eps20 has the correct interface in the inlined Routine.
    # The imports in the inlined routine should have been followed and
    # hence 'eps20' resolved.
    inlined = container.find_routine_psyir("my_sub_inlined_",
                                           allow_private=True)
    eps_sym = inlined.symbol_table.lookup("eps20")
    assert not eps_sym.is_unresolved
    assert eps_sym.is_import
    assert eps_sym.interface.container_symbol.name == "ice_params"


# TODO 2668 Remove test.
def test_module_inline_deprecation_warning():
    '''Tests that the transformation gives the expected deprecation warning
    when an options dict is provided.
    '''
    psy, invoke = get_invoke("4.6_multikernel_invokes.f90", "lfric",
                             name="invoke_0", dist_mem=False)
    kern_call = invoke.schedule.walk(CodedKern)[0]
    inline_trans = CopyRoutineToLocalContainerTrans()
    with warnings.catch_warnings(record=True) as w:
        # Cause all warnings to be triggered.
        warnings.simplefilter("always")
        inline_trans.apply(kern_call, options={"a": "test"})
        assert len(w) == 1
        assert issubclass(w[0].category, DeprecationWarning)
        assert ("PSyclone Deprecation Warning: The 'options' parameter to "
                "Transformation.apply and Transformation.validate are now "
                "deprecated. Please use "
                "the individual arguments, or unpack the options with "
                "**options. See the Transformations section of the "
                "User guide for more details" in str(w[0].message))


@pytest.mark.parametrize("visibility, initialiser, should_inline", [
    ("public", "", True),
    ("public", "= 0", True),
    ("private", "", False),
    ("private", "= 0", False)])
def test_module_inline_module_variable(visibility, initialiser, should_inline,
                                       fortran_reader, fortran_writer):
    """Check that public module variables are imported into a copied
    routine, while private module variables remain unsupported.
    """
    psyir = fortran_reader.psyir_from_source(f'''
    module source_mod
      implicit none
      integer, {visibility} :: shared_value {initialiser}
    contains
      subroutine set_value()
        shared_value = 1
      end subroutine set_value
    end module source_mod
    module caller_mod
      use source_mod, only: set_value
    contains
      subroutine invoke()
        call set_value()
      end subroutine invoke
    end module caller_mod
    ''')
    call = psyir.walk(Call)[0]
    trans = CopyRoutineToLocalContainerTrans()

    if should_inline:
        trans.apply(call)
        output = fortran_writer(psyir).lower()
        assert "use source_mod, only : shared_value" in output
        assert "shared_value = 1" in output
    else:
        with pytest.raises(TransformationError) as err:
            trans.apply(call)
        assert ("shared_value" in str(err.value) and
                "declared in the callee module scope" in str(err.value))


def test_validate_shadowed_source_module(fortran_reader):
    """Check that validation rejects a local symbol shadowing the module
    whose public variable must be imported into the copied routine.
    """
    psyir = fortran_reader.psyir_from_source("""
    module source_mod
      integer, public :: shared_value
    contains
      subroutine set_value()
        integer :: source_mod
        shared_value = source_mod
      end subroutine set_value
    end module source_mod

    module caller_mod
      use source_mod, only: set_value
    contains
      subroutine invoke()
        call set_value()
      end subroutine invoke
    end module caller_mod
    """)
    call = psyir.walk(Call)[0]
    trans = CopyRoutineToLocalContainerTrans()
    with pytest.raises(TransformationError) as err:
        trans.validate(call)
    assert ("routine 'set_value' cannot be module-inlined because "
            "the subroutine contains a symbol 'source_mod' which shadows "
            "the name of a module that it may need to import" in
            str(err.value))
