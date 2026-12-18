# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""Tests for the KernelInlineTrans transformation."""

import pytest
from fparser.common.readfortran import FortranStringReader

from psyclone.domain.common.transformations import (
    KernelInlineTrans,
)
from psyclone.domain.lfric import LFRicKern, LFRicLoop
from psyclone.domain.lfric.transformations import LFRicColourAndOMPTrans
from psyclone.psyGen import CodedKern
from psyclone.psyir.nodes import (
    ArrayReference,
    Assignment,
    Call,
    CodeBlock,
    Fparser2CodeBlock,
    Literal,
    Loop,
    Node,
    Reference,
)
from psyclone.psyir.symbols import ImportInterface, ScalarType
from psyclone.psyir.transformations import (
    CopyRoutineToLocalContainerTrans,
    TransformationError,
)
from psyclone.tests.gocean_build import GOceanBuild
from psyclone.tests.lfric_build import LFRicBuild
from psyclone.tests.utilities import get_invoke
from psyclone.transformations import LFRicColourTrans


def _add_lfric_kernel_body(kern: CodedKern, use_map: bool = False,
                           statement_count: int = 1):
    """Add a simple executable body to an otherwise empty test kernel.

    The test kernel source uses wildcard imports for the LFRic kind symbols.
    Make these imports explicit so that InlineTrans can prove that the body
    has no unresolved outer-scope accesses.

    TODO #3602: Test LFRic kernels should use qualified imports.

    :param kern: the module-inlined LFRic kernel.
    :param use_map: whether to index the output field using its dofmap.
    :param statement_count: number of assignments to add.

    """
    routine = kern.get_callees()[0]
    constants = routine.symbol_table.lookup("constants_mod")
    routine.symbol_table.lookup("i_def").interface = ImportInterface(
        constants)
    routine.symbol_table.lookup("r_def").interface = ImportInterface(
        constants)

    arguments = routine.symbol_table.argument_list
    if kern.iterates_over == "domain":
        scalar_idx = 2
        field_idx = 3
    else:
        scalar_idx = 1
        field_idx = 2
    for idx in range(1, statement_count + 1):
        index = Literal(str(idx), ScalarType.integer_type())
        if use_map:
            index = ArrayReference.create(arguments[8], [index])
        lhs = ArrayReference.create(arguments[field_idx], [index])
        routine.addchild(Assignment.create(
            lhs, Reference(arguments[scalar_idx])))


def test_kernel_inline_trans_str_and_invalid_target():
    """Test the transformation description and target-type validation."""
    trans = KernelInlineTrans()
    assert str(trans) == (
        "Mark a PSyKAl kernel for inlining when it is lowered.")

    with pytest.raises(TransformationError) as err:
        trans.apply(Node())
    assert ("Target of a KernelInlineTrans must be a sub-class of "
            "psyGen.CodedKern but got 'Node'" in str(err.value))


def test_kernel_inline_trans_marks_only_target_call():
    """The transformation marks only the supplied call site."""
    _, invoke = get_invoke("4.2_multikernel_invokes.f90", "lfric",
                           idx=0, dist_mem=False)
    kernels = invoke.schedule.walk(CodedKern)
    trans = KernelInlineTrans()

    assert not kernels[0].inline
    trans.apply(kernels[0])
    trans.apply(kernels[0])
    assert kernels[0].inline
    assert not kernels[1].inline

    copied_kernels = invoke.schedule.copy().walk(CodedKern)
    assert copied_kernels[0].inline
    assert not copied_kernels[1].inline


def test_kernel_inline_trans_defers_body_validation(parser, capsys):
    """Routine-body restrictions are checked only during lowering."""
    _, invoke = get_invoke("1_single_invoke.f90", "lfric",
                           idx=0, dist_mem=False)
    kernel = invoke.schedule.walk(CodedKern)[0]
    CopyRoutineToLocalContainerTrans().apply(kernel)
    routine = kernel.get_callees()[0]
    reader = FortranStringReader("""
        subroutine test()
          write(*,*) 'unsupported'
        end subroutine test
    """)
    statement = parser(reader).children[0].children[1]
    routine.addchild(Fparser2CodeBlock(
        statement, CodeBlock.Structure.STATEMENT))

    # The transformation only sets the flag
    KernelInlineTrans().apply(kernel)
    assert kernel.inline

    # It is while lowering that the actual InlineTrans is attempted
    lowered = kernel.lower_to_language_level()
    assert isinstance(lowered, Call)
    assert capsys.readouterr().out == (
        "Deferred-Inline failed for kernel 'testkern_code_inlined_' due to: "
        "Transformation Error: Routine 'testkern_code_inlined_' contains "
        "one or more CodeBlocks and therefore cannot be inlined. (If you "
        "are confident that the code may safely be inlined despite this "
        "then use the `permit_codeblocks=True` argument to "
        "InlineTrans.apply() to override.)\n")


def test_kernel_inline_trans_lfric_colouring(tmp_path):
    """Test deferred LFRic arguments, loop bounds and generated code."""
    psy, invoke = get_invoke("1_single_invoke.f90", "lfric",
                             idx=0, dist_mem=False)
    kernel = invoke.schedule.walk(CodedKern)[0]
    CopyRoutineToLocalContainerTrans().apply(kernel)
    _add_lfric_kernel_body(kernel, use_map=True)
    KernelInlineTrans().apply(kernel)

    # Colouring after the inline request changes arguments that are only
    # constructed when the kernel is lowered.
    LFRicColourTrans().apply(invoke.schedule.walk(LFRicLoop)[0])
    code = str(psy.gen)

    # The code is inlined inside the LFRic loop
    assert "call testkern_code_inlined_" not in code
    assert """
      do cell = 1, last_edge_cell_all_colours(colour), 1
        ! Deferred-Inline successful for kernel 'testkern_code_inlined_'
        f1_data(map_w1(1 - 1 + LBOUND(map_w1, dim=1),cmap(colour,cell))) = a
    """ in code

    # Code generation lowers a copy and must preserve the DSL-level original.
    assert isinstance(invoke.schedule.walk(CodedKern)[0], CodedKern)
    assert invoke.schedule.walk(CodedKern)[0].inline
    assert LFRicBuild(tmp_path).code_compiles(psy)


def test_kernel_inline_trans_gocean(capsys, tmp_path):
    """The deferred transformation is generic across CodedKern APIs."""
    psy, invoke = get_invoke("single_invoke.f90", "gocean",
                             idx=0, dist_mem=False)
    kernel = invoke.schedule.walk(CodedKern)[0]
    CopyRoutineToLocalContainerTrans().apply(kernel)
    KernelInlineTrans().apply(kernel)

    # The code is inlined inside the GOcean loop
    code = str(psy.gen)
    assert "call compute_cu_code_inlined_" not in code
    assert """
      do i = cu_fld%internal%xstart, cu_fld%internal%xstop, 1
        ! Deferred-Inline successful for kernel 'compute_cu_code_inlined_'
        cu_fld%data(i,j) = 0.5d0 * (p_fld%data(i + 1,j) + """ in code
    assert capsys.readouterr().out == (
        "Deferred-Inline successful for kernel 'compute_cu_code_inlined_'\n")
    assert GOceanBuild(tmp_path).code_compiles(psy)


def test_kernel_inline_trans_empty_body_does_not_skip_sibling():
    """Removing an empty marked kernel must not skip a following kernel."""
    _, invoke = get_invoke("4.2_multikernel_invokes.f90", "lfric",
                           idx=0, dist_mem=False)
    schedule = invoke.schedule
    # This has two lfric loops with two kernels, fuse them in the first loop
    # manually (no validation)
    loops = schedule.walk(LFRicLoop)
    # Count how many loops occur before this one so that we can find
    # the lowered instance.
    prior_loops = 0
    for child in schedule.children:
        if child is loops[0]:
            break
        if isinstance(child, Loop):
            prior_loops += 1

    second_loop = loops[1].detach()
    second_kernel = second_loop.loop_body[0].detach()
    loops[0].loop_body.addchild(second_kernel)

    # Now inline the first kernel (which has en empty body)
    kernels = schedule.walk(CodedKern)
    CopyRoutineToLocalContainerTrans().apply(kernels[0])
    KernelInlineTrans().apply(kernels[0])

    # The resulting body only have one call, that of the second kernel
    schedule.lower_to_language_level()
    loop = schedule.walk(Loop)[prior_loops]
    assert len(loop.loop_body.children) == 1
    assert isinstance(loop.loop_body[0], Call)


@pytest.mark.parametrize("statement_count", [0, 2])
def test_kernel_inline_trans_domain_splicing(statement_count):
    """A domain kernel may inline to zero or multiple statements."""
    _, invoke = get_invoke("25.1_kern_two_domain.f90", "lfric",
                           idx=0, dist_mem=False)
    schedule = invoke.schedule
    # Keep one domain loop so that the final number of statements is solely
    # determined by the inlined routine body.
    schedule.walk(LFRicLoop)[1].detach()
    kernel = schedule.walk(CodedKern)[0]
    CopyRoutineToLocalContainerTrans().apply(kernel)
    if statement_count:
        _add_lfric_kernel_body(kernel, statement_count=statement_count)
    KernelInlineTrans().apply(kernel)

    schedule.lower_to_language_level()
    assert len(schedule.children) == 11 + statement_count
    assert all(isinstance(child, Assignment) for child in schedule.children)


def test_kernel_inline_trans_rechecks_callees(monkeypatch, capsys):
    """Polymorphism introduced after marking is caught during lowering."""
    _, invoke = get_invoke("1_single_invoke.f90", "lfric",
                           idx=0, dist_mem=False)
    kernel = invoke.schedule.walk(CodedKern)[0]
    CopyRoutineToLocalContainerTrans().apply(kernel)
    KernelInlineTrans().apply(kernel)
    routine = kernel.get_callees()[0]
    monkeypatch.setattr(Call, "get_callees", lambda _: [routine, routine])

    lowered = kernel.lower_to_language_level()
    assert isinstance(lowered, Call)
    assert capsys.readouterr().out == (
        "Deferred-Inline failed for kernel 'testkern_code_inlined_' due to: "
        "Transformation Error: Cannot inline routine "
        "'testkern_code_inlined_' because its call has 2 possible callees. "
        "The 'allow_no_args_check_if_only_one_callee' option requires exactly "
        "one callee.\n")


def test_lfric_kernel_with_automatic_array(tmp_path, monkeypatch):
    '''
    Test that Colouring, adding OpenMP and then Inlining a kernel that has
    temporary automatic arrays and is polymorphic works as expected.


    '''
    # TODO #3601: Polymorphic kernels are not inlined yet, so monkeypatch
    # callee resolution to select the double-precision implementation.
    get_callees = LFRicKern.get_callees

    def get_double_precision_callee(kernel):
        routines = get_callees(kernel)
        if kernel.name == "dg_matrix_vector_code":
            routines = [routine for routine in routines
                        if routine.name == "dg_matrix_vector_code_r_double"]
            # Module inlining also needs the call to name this implementation.
            kernel.routine = Reference(routines[0].symbol)
            kernel._schedules = routines
        return routines

    monkeypatch.setattr(LFRicKern, "get_callees", get_double_precision_callee)

    psy, invoke = get_invoke("15.1.11_builtin_and_op_kernel_invoke.f90",
                             idx=0, api="lfric", dist_mem=True)

    kmit = CopyRoutineToLocalContainerTrans()
    ompt = LFRicColourAndOMPTrans()
    inline_trans = KernelInlineTrans()
    ompt.apply(invoke.schedule)
    for ker in invoke.schedule.walk(CodedKern):
        kmit.apply(ker)
        inline_trans.apply(ker)

    assert """
    allocate(x_e(ndf_as1_f2__1))
    allocate(lhs_e(ndf_ads1_f4__1))
    !$omp parallel default(shared) private(cell)
    !$omp do schedule(static)
    do cell = 1, loop1_stop, 1
      ! deferred-inline successful for kernel 'dg_matrix_vector_code_r_\
double_inlined_'
      do k = 0, nlayers_f4 - 1, 1_i_def
        do df_1 = 1, ndf_as1_f2__1, 1_i_def
          x_e(df_1) = f2_data(map_as1_f2__1(df_1 - 1 + lbound(map_as1_f2__1, \
dim=1),cell) + k)
        enddo
        ik = (cell - 1) * nlayers_f4 + k + 1
        lhs_e = matmul(mass_matrix_local_stencil(:,:,ik), x_e)
        do df_1 = 1, ndf_ads1_f4__1, 1_i_def
          f4_data(map_ads1_f4__1(df_1 - 1 + lbound(map_ads1_f4__1, dim=1),\
cell) + k) = lhs_e(df_1)
        enddo
      enddo
    enddo
    !$omp end do
    !$omp end parallel
    deallocate(lhs_e)
    deallocate(x_e)""" in str(psy.gen).lower()
    assert LFRicBuild(tmp_path).code_compiles(psy)
