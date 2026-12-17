# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' This module tests the support for Column-Matrix-Assembly operators in
the LFRic API using pytest. '''

import os

import pytest

from psyclone.configuration import Config
from psyclone.domain.lfric import LFRicConstants
from psyclone.errors import InternalError
from psyclone.gen_kernel_stub import generate
from psyclone.parse.algorithm import parse
from psyclone.psyGen import PSyFactory
from psyclone.tests.lfric_build import LFRicBuild

# Constants
BASE_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                         "test_files", "lfric")

TEST_API = "lfric"


@pytest.fixture(scope="function", autouse=True)
def setup():
    '''Make sure that all tests here use LFRic as API.'''
    Config.get().api = "lfric"


def test_cma_operator_arg_lfricconst_properties(monkeypatch):
    ''' Tests that properties of supported CMA operator arguments
    ('real'-valued 'columnwise_operator_type') defined in LFRicConstants
    are correctly set up in the LFRicKernelArgument class.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "20.5_multi_cma_invoke.f90"), api=TEST_API)
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)
    schedule = psy.invokes.invoke_list[0].schedule
    kernel = schedule.kernels()[0]
    cma_op_arg = kernel.arguments.args[2]

    assert cma_op_arg.module_name == "columnwise_operator_mod"
    assert cma_op_arg.data_type == "columnwise_operator_type"
    assert cma_op_arg.proxy_data_type == "columnwise_operator_proxy_type"
    assert cma_op_arg.intrinsic_type == "real"
    assert cma_op_arg.precision == "r_solver"

    # Monkeypatch to check with an invalid argument type of an
    # operator argument. The LFRicConstants class needs to be
    # initialised before the monkeypatch.
    _ = LFRicConstants()
    monkeypatch.setattr(LFRicConstants, "VALID_OPERATOR_NAMES",
                        ["calico"])
    monkeypatch.setattr(cma_op_arg, "_argument_type", "calico")

    with pytest.raises(InternalError, match=(
        r"Expected 'gh_operator' or 'gh_columnwise_operator' "
        r"argument type but found 'calico'\."
    )):
        cma_op_arg._init_data_type_properties(None, check=False)


def test_cma_asm(tmpdir, dist_mem):
    ''' Test that we generate correct code for an invoke containing
    a kernel that assembles a CMA operator.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.0_cma_assembly.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert ("use operator_mod, only : operator_proxy_type, operator_type\n"
            in code)
    assert ("use columnwise_operator_mod, only : columnwise_operator_proxy_"
            "type, columnwise_operator_type\n" in code)
    assert "type(operator_proxy_type) :: lma_op1_proxy\n" in code
    assert ("real(kind=r_def), pointer, dimension(:,:,:) :: "
            "lma_op1_local_stencil => null()" in code)
    assert ("type(columnwise_operator_type), intent(inout) :: cma_op1"
            in code)
    assert "type(columnwise_operator_proxy_type) :: cma_op1_proxy" in code
    assert ("real(kind=r_solver), pointer, dimension(:,:,:) :: "
            "cma_op1_cma_matrix => null()" in code)
    assert "type(mesh_type), pointer :: mesh => null()" in code
    assert "integer(kind=i_def) :: ncell_2d" in code
    assert ("integer(kind=i_def), pointer :: cbanded_map_ads1_lma_op1__1(:,:) "
            "=> null()") in code
    assert ("integer(kind=i_def), pointer :: cbanded_map_ads2_lma_op1__1(:,:) "
            "=> null()") in code
    assert "ncell_2d = mesh%get_ncells_2d" in code
    assert "cma_op1_proxy = cma_op1%get_proxy()" in code
    assert ("call columnwise_op_asm_kernel_code(cell, nlayers_lma_op1, "
            "ncell_2d, lma_op1_proxy%ncell_3d, lma_op1_local_stencil, "
            "cma_op1_cma_matrix(:,:,:), cma_op1_nrow, cma_op1_ncol, "
            "cma_op1_bandwidth, cma_op1_alpha, cma_op1_beta, cma_op1_gamma_m, "
            "cma_op1_gamma_p, ndf_ads1_lma_op1__1, "
            "cbanded_map_ads1_lma_op1__1, ndf_ads2_lma_op1__1, "
            "cbanded_map_ads2_lma_op1__1)") in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_asm_field(tmpdir, dist_mem):
    ''' Test that we generate correct code for an invoke containing
    a kernel that assembles a CMA operator with a field as argument.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.3_cma_assembly_field.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert ("use operator_mod, only : operator_proxy_type, operator_type\n"
            in code)
    assert ("use columnwise_operator_mod, only : columnwise_operator_proxy_"
            "type, columnwise_operator_type\n" in code)
    assert "type(operator_proxy_type) :: lma_op1_proxy\n" in code
    assert "type(columnwise_operator_type), intent(inout) :: cma_op1\n" in code
    assert "type(columnwise_operator_proxy_type) :: cma_op1_proxy\n" in code
    assert ("integer(kind=i_def), pointer :: "
            "cbanded_map_as1_afield__1(:,:) => null()\n" in code)
    assert ("integer(kind=i_def), pointer :: "
            "cbanded_map_as2_lma_op1__1(:,:) => null()\n" in code)
    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "mesh => afield_proxy%vspace%get_mesh()\n" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code
    assert "cma_op1_proxy = cma_op1%get_proxy()\n" in code
    expected = (
        "call columnwise_op_asm_field_kernel_code(cell, nlayers_afield, "
        "ncell_2d, afield_data, lma_op1_proxy%ncell_3d, "
        "lma_op1_local_stencil, cma_op1_cma_matrix(:,:,:), cma_op1_nrow, "
        "cma_op1_ncol, cma_op1_bandwidth, cma_op1_alpha, cma_op1_beta, "
        "cma_op1_gamma_m, cma_op1_gamma_p, ndf_as1_afield__1, "
        "undf_as1_afield__1, map_as1_afield__1(:,cell), "
        "cbanded_map_as1_afield__1, ndf_as2_lma_op1__1, "
        "cbanded_map_as2_lma_op1__1)")
    assert expected in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_asm_scalar(dist_mem, tmpdir):
    ''' Test that we generate correct code for an invoke containing
    a kernel that assembles a CMA operator with a scalar as argument. The
    name of the scalar is deliberately chosen to provoke a clash with the
    name generated for one of the CMA parameters.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.0.1_cma_assembly_scalar.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert ("use operator_mod, only : operator_proxy_type, operator_type\n"
            in code)
    assert ("use columnwise_operator_mod, only : columnwise_operator_proxy_"
            "type, columnwise_operator_type\n" in code)
    assert "type(operator_proxy_type) :: lma_op1_proxy" in code
    assert "type(columnwise_operator_type), intent(inout) :: cma_op1" in code
    assert "type(columnwise_operator_proxy_type) :: cma_op1_proxy" in code
    assert ("integer(kind=i_def), pointer :: "
            "cbanded_map_as1_lma_op1__1(:,:) => null()" in code)
    assert ("integer(kind=i_def), pointer :: "
            "cbanded_map_as2_lma_op1__1(:,:) => null()" in code)
    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code
    assert "cma_op1_proxy = cma_op1%get_proxy()" in code
    expected = ("call columnwise_op_asm_kernel_scalar_code(cell, "
                "nlayers_lma_op1, ncell_2d, lma_op1_proxy%ncell_3d, "
                "lma_op1_local_stencil, cma_op1_cma_matrix(:,:,:), "
                "cma_op1_nrow, cma_op1_ncol, cma_op1_bandwidth, "
                "cma_op1_alpha_1, cma_op1_beta, cma_op1_gamma_m, "
                "cma_op1_gamma_p, cma_op1_alpha, ndf_as1_lma_op1__1, "
                "cbanded_map_as1_lma_op1__1, ndf_as2_lma_op1__1, "
                "cbanded_map_as2_lma_op1__1)")

    assert expected in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_asm_field_same_fs(dist_mem, tmpdir):
    ''' Test that we generate correct code for an invoke containing
    a kernel that assembles a CMA operator with a field as argument.
    In this case the fs_from and fs_to spaces of the operator are the
    same so we only need to pass in one banded dofmap.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.4_cma_assembly_field_same_fs.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert ("use operator_mod, only : operator_proxy_type, operator_type\n"
            in code)
    assert ("use columnwise_operator_mod, only : columnwise_operator_proxy_"
            "type, columnwise_operator_type\n" in code)
    assert "type(operator_proxy_type) :: lma_op1_proxy" in code
    assert ("type(columnwise_operator_type), intent(inout) :: cma_op1"
            in code)
    assert "type(columnwise_operator_proxy_type) :: cma_op1_proxy" in code
    assert ("integer(kind=i_def), pointer :: "
            "cbanded_map_as2_lma_op1__1(:,:) => null()\n" in code)
    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "mesh => lma_op1_proxy%fs_from%get_mesh()" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code
    assert "cma_op1_proxy = cma_op1%get_proxy()" in code
    if dist_mem:
        # When distributed-memory is enabled then we compute operators
        # redundantly (out to the L1 halo)
        assert "loop0_stop = mesh%get_last_halo_cell(1)\n" in code
    else:
        assert "loop0_stop = cma_op1_proxy%fs_from%get_ncell()\n" in code
    assert "do cell = loop0_start, loop0_stop, 1\n" in code
    expected = ("call columnwise_op_asm_same_fs_kernel_code(cell, "
                "nlayers_lma_op1, ncell_2d, lma_op1_proxy%ncell_3d, "
                "lma_op1_local_stencil, afield_data, "
                "cma_op1_cma_matrix(:,:,:), cma_op1_nrow, cma_op1_bandwidth, "
                "cma_op1_alpha, cma_op1_beta, cma_op1_gamma_m, "
                "cma_op1_gamma_p, ndf_as1_lma_op1__1, undf_as1_lma_op1__1, "
                "map_as1_lma_op1__1(:,cell), ndf_as2_lma_op1__1, "
                "cbanded_map_as2_lma_op1__1)")
    assert expected in code
    # We do not perform halo swaps for operators
    assert "lma_op1_proxy%is_dirty(" not in code
    assert "cma_op1_proxy%is_dirty(" not in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_apply(tmpdir, dist_mem):
    ''' Test that we generate correct code for a kernel that applies
    a CMA operator. '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.1_cma_apply.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "type(columnwise_operator_proxy_type) :: cma_op1_proxy" in code
    assert "mesh => field_a_proxy%vspace%get_mesh()" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code
    assert ("integer(kind=i_def), pointer :: cma_indirection_map_as1_"
            "field_a__1(:) => null()" in code)
    assert ("integer(kind=i_def), pointer :: "
            "cma_indirection_map_as2_field_b__1(:) => null()\n") in code
    assert ("ndf_as1_field_a__1 = field_a_proxy%vspace%get_ndf()\n"
            "    undf_as1_field_a__1 = field_a_proxy%vspace%"
            "get_undf()") in code
    assert ("cma_indirection_map_as1_field_a__1 => "
            "cma_op1_proxy%indirection_dofmap_to") in code
    assert ("cma_indirection_map_as2_field_b__1 => "
            "cma_op1_proxy%indirection_dofmap_from") in code
    assert ("call columnwise_op_app_kernel_code(cell, ncell_2d, "
            "field_a_data, field_b_data, cma_op1_cma_matrix(:,:,:), "
            "cma_op1_nrow, cma_op1_ncol, cma_op1_bandwidth, cma_op1_alpha, "
            "cma_op1_beta, cma_op1_gamma_m, cma_op1_gamma_p, "
            "ndf_as1_field_a__1, undf_as1_field_a__1, "
            "map_as1_field_a__1(:,cell), cma_indirection_map_as1_field_a__1, "
            "ndf_as2_field_b__1, undf_as2_field_b__1, "
            "map_as2_field_b__1(:,cell),"
            " cma_indirection_map_as2_field_b__1)") in code
    # We do not perform halo swaps for operators
    assert "cma_op1_proxy%is_dirty(" not in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_apply_discontinuous_spaces(tmpdir, dist_mem):
    ''' Test that we generate correct code for a kernel that applies a CMA
    operator to fields on discontinuous spaces any_discontinuous_space_1
    and w2v.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.1.2_cma_apply_disc.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    # Check any_discontinuous_space_1
    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "type(columnwise_operator_proxy_type) :: cma_op1_proxy" in code
    assert ("integer(kind=i_def), pointer :: "
            "cma_indirection_map_ads1_field_a__1(:) => null()") in code
    assert ("integer(kind=i_def), pointer :: "
            "cma_indirection_map_as1_field_b__1(:) => null()\n") in code
    assert ("ndf_ads1_field_a__1 = field_a_proxy%vspace%get_ndf()\n"
            "    undf_ads1_field_a__1 = "
            "field_a_proxy%vspace%get_undf()") in code
    assert ("cma_indirection_map_ads1_field_a__1 => "
            "cma_op1_proxy%indirection_dofmap_to") in code
    # Check w2v
    assert "type(columnwise_operator_proxy_type) :: cma_op2_proxy" in code
    assert "mesh => field_a_proxy%vspace%get_mesh()" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code
    assert ("integer(kind=i_def), pointer :: "
            "cma_indirection_map_w2v(:) => null()") in code
    assert ("integer(kind=i_def), pointer :: "
            "cma_indirection_map_as2_field_d__1(:) => null()\n") in code
    assert ("ndf_w2v = field_c_proxy%vspace%get_ndf()\n"
            "    undf_w2v = field_c_proxy%vspace%get_undf()") in code
    assert ("cma_indirection_map_w2v => "
            "cma_op2_proxy%indirection_dofmap_to") in code
    if dist_mem:
        # The kernel only *reads* from a CMA operator and writes to a
        # field on a discontinuous space - therefore we do not need to
        # loop out into the L1 halo.
        assert code.count("loop0_stop = mesh%get_last_edge_cell()") == 2
    else:
        assert "loop0_stop = field_a_proxy%vspace%get_ncell()" in code
        assert "loop0_stop = field_c_proxy%vspace%get_ncell()" in code

    # Check any_discontinuous_space_1
    assert ("call columnwise_op_app_anydspace_kernel_code(cell, "
            "ncell_2d, field_a_data, field_b_data, "
            "cma_op1_cma_matrix(:,:,:), cma_op1_nrow, cma_op1_ncol, "
            "cma_op1_bandwidth, cma_op1_alpha, cma_op1_beta, "
            "cma_op1_gamma_m, cma_op1_gamma_p, ndf_ads1_field_a__1, "
            "undf_ads1_field_a__1, map_ads1_field_a__1(:,cell), "
            "cma_indirection_map_ads1_field_a__1, ndf_as1_field_b__1, "
            "undf_as1_field_b__1, map_as1_field_b__1(:,cell), "
            "cma_indirection_map_as1_field_b__1") in code
    # Check w2v
    assert ("call columnwise_op_app_w2v_kernel_code(cell, ncell_2d, "
            "field_c_data, field_d_data, cma_op2_cma_matrix(:,:,:), "
            "cma_op2_nrow, cma_op2_ncol, cma_op2_bandwidth, cma_op2_alpha, "
            "cma_op2_beta, cma_op2_gamma_m, cma_op2_gamma_p, ndf_w2v, "
            "undf_w2v, map_w2v(:,cell), cma_indirection_map_w2v, "
            "ndf_as2_field_d__1, undf_as2_field_d__1, map_as2_field_d__1"
            "(:,cell), cma_indirection_map_as2_field_d__1)") in code

    if dist_mem:
        # Check any_discontinuous_space_1
        assert "call field_a_proxy%set_dirty()" in code
        assert "cma_op1_proxy%is_dirty(" not in code
        # Check w2v
        assert "call field_c_proxy%set_dirty()" in code
        assert "cma_op2_proxy%is_dirty(" not in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_apply_same_space(dist_mem, tmpdir):
    ''' Test that we generate correct code for
    a kernel that applies a CMA operator which has the same to- and from-
    spaces.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.1.1_cma_apply_same_spaces.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "type(columnwise_operator_proxy_type) :: cma_op1_proxy" in code
    assert "mesh => field_a_proxy%vspace%get_mesh()" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code
    assert ("integer(kind=i_def), pointer :: cma_indirection_map_as2_"
            "field_a__1(:) => null()\n") in code
    assert ("ndf_as2_field_a__1 = field_a_proxy%vspace%get_ndf()\n"
            "    undf_as2_field_a__1 = field_a_proxy%vspace%"
            "get_undf()") in code
    assert ("cma_indirection_map_as2_field_a__1 => "
            "cma_op1_proxy%indirection_dofmap_to") in code
    assert ("call columnwise_op_app_same_fs_kernel_code(cell, ncell_2d, "
            "field_a_data, field_b_data, "
            "cma_op1_cma_matrix(:,:,:), cma_op1_nrow, "
            "cma_op1_bandwidth, cma_op1_alpha, "
            "cma_op1_beta, cma_op1_gamma_m, cma_op1_gamma_p, "
            "ndf_as2_field_a__1, undf_as2_field_a__1, "
            "map_as2_field_a__1(:,cell), "
            "cma_indirection_map_as2_field_a__1)") in code
    if dist_mem:
        assert "call field_a_proxy%set_dirty()" in code
        assert "cma_op1_proxy%is_dirty(" not in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_matrix_matrix(tmpdir, dist_mem):
    ''' Test that we generate correct code for an invoke containing
    a kernel that performs a matrix-matrix CMA calculation '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.2_cma_matrix_matrix.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "mesh => cma_opa_proxy%fs_from%get_mesh()" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code

    if dist_mem:
        # When distributed-memory is enabled then we compute operators
        # redundantly (out to the L1 halo)
        assert "loop0_stop = mesh%get_last_halo_cell(1)\n" in code
    else:
        assert "loop0_stop = cma_opc_proxy%fs_from%get_ncell()\n" in code

    assert ("call columnwise_op_mul_kernel_code(cell, "
            "ncell_2d, "
            "cma_opa_cma_matrix(:,:,:), cma_opa_nrow, cma_opa_ncol, "
            "cma_opa_bandwidth, cma_opa_alpha, "
            "cma_opa_beta, cma_opa_gamma_m, cma_opa_gamma_p, "
            "cma_opb_cma_matrix(:,:,:), cma_opb_nrow, cma_opb_ncol, "
            "cma_opb_bandwidth, cma_opb_alpha, "
            "cma_opb_beta, cma_opb_gamma_m, cma_opb_gamma_p, "
            "cma_opc_cma_matrix(:,:,:), cma_opc_nrow, cma_opc_ncol, "
            "cma_opc_bandwidth, cma_opc_alpha, "
            "cma_opc_beta, cma_opc_gamma_m, cma_opc_gamma_p)") in code
    if dist_mem:
        assert "_dirty(" not in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_matrix_matrix_2scalars(tmpdir, dist_mem):
    ''' Test that we generate correct code for an invoke containing
    a kernel that performs a matrix-matrix CMA calculation including
    scalar arguments. '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH,
                     "20.2.1_cma_matrix_matrix.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)
    assert "integer(kind=i_def) :: ncell_2d" in code
    assert "mesh => cma_opa_proxy%fs_from%get_mesh()" in code
    assert "ncell_2d = mesh%get_ncells_2d()" in code

    if dist_mem:
        # When distributed-memory is enabled then we compute operators
        # redundantly (out to the L1 halo)
        assert "loop0_stop = mesh%get_last_halo_cell(1)\n" in code
    else:
        assert "loop0_stop = cma_opc_proxy%fs_from%get_ncell()\n" in code

    assert ("call columnwise_op_mul_2scalars_kernel_code(cell, "
            "ncell_2d, "
            "cma_opa_cma_matrix(:,:,:), cma_opa_nrow, cma_opa_ncol, "
            "cma_opa_bandwidth, cma_opa_alpha, "
            "cma_opa_beta, cma_opa_gamma_m, cma_opa_gamma_p, "
            "alpha, "
            "cma_opb_cma_matrix(:,:,:), cma_opb_nrow, cma_opb_ncol, "
            "cma_opb_bandwidth, cma_opb_alpha, "
            "cma_opb_beta, cma_opb_gamma_m, cma_opb_gamma_p, "
            "beta, "
            "cma_opc_cma_matrix(:,:,:), cma_opc_nrow, cma_opc_ncol, "
            "cma_opc_bandwidth, cma_opc_alpha, "
            "cma_opc_beta, cma_opc_gamma_m, cma_opc_gamma_p)") in code
    if dist_mem:
        assert "_dirty(" not in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_cma_multi_kernel(tmpdir, dist_mem):
    ''' Test that we generate correct code when an invoke contains multiple
    kernels with CMA operator arguments.

    '''
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "20.5_multi_cma_invoke.f90"),
        api=TEST_API)
    psy = PSyFactory(TEST_API,
                     distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    assert ("    afield_proxy = afield%get_proxy()\n"
            "    afield_data => afield_proxy%data\n"
            "    lma_op1_proxy = lma_op1%get_proxy()\n"
            "    lma_op1_local_stencil => lma_op1_proxy%local_stencil\n"
            "    cma_op1_proxy = cma_op1%get_proxy()\n"
            "    field_a_proxy = field_a%get_proxy()\n"
            "    field_a_data => field_a_proxy%data\n"
            "    field_b_proxy = field_b%get_proxy()\n"
            "    field_b_data => field_b_proxy%data\n"
            "    cma_opb_proxy = cma_opb%get_proxy()\n"
            "    cma_opc_proxy = cma_opc%get_proxy()\n") in code

    assert "cma_op1_cma_matrix => cma_op1_proxy%columnwise_matrix\n" in code
    assert "cma_op1_ncol = cma_op1_proxy%ncol\n" in code
    assert "cma_op1_nrow = cma_op1_proxy%nrow\n" in code
    assert "cma_op1_bandwidth = cma_op1_proxy%bandwidth\n" in code
    assert "cma_op1_alpha = cma_op1_proxy%alpha\n" in code
    assert "cma_op1_beta = cma_op1_proxy%beta\n" in code

    assert ("    cbanded_map_as1_afield__1 => "
            "cma_op1_proxy%column_banded_dofmap_to\n"
            "    cbanded_map_as2_lma_op1__1 => "
            "cma_op1_proxy%column_banded_dofmap_from\n") in code
    assert ("cma_indirection_map_as1_field_a__1 => "
            "cma_op1_proxy%indirection_dofmap_to\n"
            "    cma_indirection_map_as2_field_b__1 => "
            "cma_op1_proxy%indirection_dofmap_from\n") in code

    if dist_mem:
        # When distributed-memory is enabled then we compute operators
        # redundantly (out to the L1 halo). Since the field that the
        # CMA operator is applied to is on any-space, we must assume
        # the worst and also loop out to L1 for it too.
        assert code.count("_stop = mesh%get_last_halo_cell(1)\n") == 3
    else:
        assert ("    loop0_stop = cma_op1_proxy%fs_from%get_ncell()\n"
                "    loop1_start = 1\n"
                "    loop1_stop = field_a_proxy%vspace%get_ncell()\n"
                "    loop2_start = 1\n"
                "    loop2_stop = cma_opc_proxy%fs_from%get_ncell()\n"
                in code)

    assert ("call columnwise_op_asm_field_kernel_code(cell, nlayers_afield, "
            "ncell_2d, afield_data, lma_op1_proxy%ncell_3d, "
            "lma_op1_local_stencil, cma_op1_cma_matrix(:,:,:), cma_op1_nrow, "
            "cma_op1_ncol, cma_op1_bandwidth, cma_op1_alpha, cma_op1_beta, "
            "cma_op1_gamma_m, cma_op1_gamma_p, ndf_as1_afield__1, "
            "undf_as1_afield__1, map_as1_afield__1(:,cell), "
            "cbanded_map_as1_afield__1, ndf_as2_lma_op1__1, "
            "cbanded_map_as2_lma_op1__1)") in code
    assert ("call columnwise_op_app_kernel_code(cell, ncell_2d, "
            "field_a_data, field_b_data, cma_op1_cma_matrix(:,:,:), "
            "cma_op1_nrow, cma_op1_ncol, cma_op1_bandwidth, cma_op1_alpha, "
            "cma_op1_beta, cma_op1_gamma_m, cma_op1_gamma_p, "
            "ndf_as1_field_a__1, undf_as1_field_a__1, "
            "map_as1_field_a__1(:,cell), cma_indirection_map_as1_field_a__1, "
            "ndf_as2_field_b__1, undf_as2_field_b__1, "
            "map_as2_field_b__1(:,cell), "
            "cma_indirection_map_as2_field_b__1)\n") in code
    assert ("call columnwise_op_mul_kernel_code(cell, ncell_2d, "
            "cma_op1_cma_matrix(:,:,:), cma_op1_nrow, cma_op1_ncol, "
            "cma_op1_bandwidth, cma_op1_alpha, cma_op1_beta, cma_op1_gamma_m, "
            "cma_op1_gamma_p, "
            "cma_opb_cma_matrix(:,:,:), cma_opb_nrow, cma_opb_ncol, "
            "cma_opb_bandwidth, cma_opb_alpha, cma_opb_beta, cma_opb_gamma_m, "
            "cma_opb_gamma_p, "
            "cma_opc_cma_matrix(:,:,:), cma_opc_nrow, cma_opc_ncol, "
            "cma_opc_bandwidth, cma_opc_alpha, cma_opc_beta, cma_opc_gamma_m, "
            "cma_opc_gamma_p)") in code

    assert LFRicBuild(tmpdir).code_compiles(psy)


# Tests for the kernel-stub generator
def test_cma_asm_stub_gen():
    ''' Test the kernel-stub generator for CMA operator assembly.

    '''
    path = os.path.join(BASE_PATH, "columnwise_op_asm_kernel_mod.F90")
    result = generate(path, api=TEST_API)

    expected = """\
module columnwise_op_asm_kernel_mod
  implicit none
  public

  contains
  subroutine columnwise_op_asm_kernel_code(cell, nlayers_op_1, ncell_2d, \
op_1_ncell_3d, op_1, cma_op_2, cma_op_2_nrow, cma_op_2_ncol, \
cma_op_2_bandwidth, cma_op_2_alpha, cma_op_2_beta, cma_op_2_gamma_m, \
cma_op_2_gamma_p, ndf_ads1_op_1__1, cbanded_map_ads1_op_1__1, \
ndf_ads2_op_1__1, cbanded_map_ads2_op_1__1)
    use constants_mod
    integer(kind=i_def), intent(in) :: nlayers_op_1
    integer(kind=i_def), intent(in) :: ndf_ads1_op_1__1
    integer(kind=i_def), dimension(ndf_ads1_op_1__1,nlayers_op_1), \
intent(in) :: cbanded_map_ads1_op_1__1
    integer(kind=i_def), intent(in) :: ndf_ads2_op_1__1
    integer(kind=i_def), dimension(ndf_ads2_op_1__1,nlayers_op_1), \
intent(in) :: cbanded_map_ads2_op_1__1
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: ncell_2d
    integer(kind=i_def), intent(in) :: cma_op_2_nrow
    integer(kind=i_def), intent(in) :: cma_op_2_ncol
    integer(kind=i_def), intent(in) :: cma_op_2_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_2_alpha
    integer(kind=i_def), intent(in) :: cma_op_2_beta
    integer(kind=i_def), intent(in) :: cma_op_2_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_2_gamma_p
    real(kind=r_def), dimension(cma_op_2_bandwidth,cma_op_2_nrow,ncell_2d)\
, intent(inout) :: cma_op_2
    integer(kind=i_def), intent(in) :: op_1_ncell_3d
    real(kind=r_def), dimension(op_1_ncell_3d,ndf_ads1_op_1__1,\
ndf_ads2_op_1__1), intent(in) :: op_1


  end subroutine columnwise_op_asm_kernel_code

end module columnwise_op_asm_kernel_mod
"""
    for line in expected.split("\n"):
        assert line in result, line


def test_cma_asm_with_field_stub_gen():
    ''' Test the kernel-stub generator for CMA operator assembly when a
    field is involved.

    '''
    result = generate(os.path.join(BASE_PATH,
                                   "columnwise_op_asm_field_kernel_mod.F90"),
                      api=TEST_API)

    expected = """\
module columnwise_op_asm_field_kernel_mod
  implicit none
  public

  contains
  subroutine columnwise_op_asm_field_kernel_code(cell, nlayers_field_1, \
ncell_2d, field_1_as1_field_1__1, op_2_ncell_3d, op_2, cma_op_3, \
cma_op_3_nrow, cma_op_3_ncol, cma_op_3_bandwidth, cma_op_3_alpha, \
cma_op_3_beta, cma_op_3_gamma_m, cma_op_3_gamma_p, ndf_as1_field_1__1, \
undf_as1_field_1__1, map_as1_field_1__1, cbanded_map_as1_field_1__1, \
ndf_as2_op_2__1, cbanded_map_as2_op_2__1)
    use constants_mod
    integer(kind=i_def), intent(in) :: nlayers_field_1
    integer(kind=i_def), intent(in) :: ndf_as1_field_1__1
    integer(kind=i_def), dimension(ndf_as1_field_1__1), intent(in) :: \
map_as1_field_1__1
    integer(kind=i_def), dimension(ndf_as1_field_1__1,nlayers_field_1), \
intent(in) :: cbanded_map_as1_field_1__1
    integer(kind=i_def), intent(in) :: ndf_as2_op_2__1
    integer(kind=i_def), dimension(ndf_as2_op_2__1,nlayers_field_1), \
intent(in) :: cbanded_map_as2_op_2__1
    integer(kind=i_def), intent(in) :: undf_as1_field_1__1
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: ncell_2d
    integer(kind=i_def), intent(in) :: cma_op_3_nrow
    integer(kind=i_def), intent(in) :: cma_op_3_ncol
    integer(kind=i_def), intent(in) :: cma_op_3_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_3_alpha
    integer(kind=i_def), intent(in) :: cma_op_3_beta
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_p
    real(kind=r_def), dimension(cma_op_3_bandwidth,cma_op_3_nrow,ncell_2d)\
, intent(inout) :: cma_op_3
    real(kind=r_def), dimension(undf_as1_field_1__1), intent(in) :: \
field_1_as1_field_1__1
    integer(kind=i_def), intent(in) :: op_2_ncell_3d
    real(kind=r_def), dimension(op_2_ncell_3d,ndf_as1_field_1__1,\
ndf_as2_op_2__1), intent(in) :: op_2


  end subroutine columnwise_op_asm_field_kernel_code

end module columnwise_op_asm_field_kernel_mod
"""
    for line in expected.split("\n"):
        assert line in result, line


def test_cma_asm_same_fs_stub_gen():
    ''' Test the kernel-stub generator for CMA operator assembly when the
    to and from spaces are the same.

    '''
    result = generate(os.path.join(BASE_PATH,
                                   "columnwise_op_asm_same_fs_kernel_mod.F90"),
                      api=TEST_API)

    expected = """\
module columnwise_op_asm_same_fs_kernel_mod
  implicit none
  public

  contains
  subroutine columnwise_op_asm_same_fs_kernel_code(cell, nlayers_op_1, \
ncell_2d, op_1_ncell_3d, op_1, field_2_as1_op_1__1, cma_op_3, cma_op_3_nrow, \
cma_op_3_bandwidth, cma_op_3_alpha, cma_op_3_beta, cma_op_3_gamma_m, \
cma_op_3_gamma_p, ndf_as1_op_1__1, undf_as1_op_1__1, map_as1_op_1__1, \
ndf_as2_op_1__1, cbanded_map_as2_op_1__1)
    use constants_mod
    integer(kind=i_def), intent(in) :: nlayers_op_1
    integer(kind=i_def), intent(in) :: ndf_as1_op_1__1
    integer(kind=i_def), dimension(ndf_as1_op_1__1), intent(in) :: \
map_as1_op_1__1
    integer(kind=i_def), intent(in) :: ndf_as2_op_1__1
    integer(kind=i_def), dimension(ndf_as2_op_1__1,nlayers_op_1), intent(in) \
:: cbanded_map_as2_op_1__1
    integer(kind=i_def), intent(in) :: undf_as1_op_1__1
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: ncell_2d
    integer(kind=i_def), intent(in) :: cma_op_3_nrow
    integer(kind=i_def), intent(in) :: cma_op_3_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_3_alpha
    integer(kind=i_def), intent(in) :: cma_op_3_beta
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_p
    real(kind=r_def), dimension(cma_op_3_bandwidth,cma_op_3_nrow,ncell_2d)\
, intent(inout) :: cma_op_3
    real(kind=r_def), dimension(undf_as1_op_1__1), intent(in) :: \
field_2_as1_op_1__1
    integer(kind=i_def), intent(in) :: op_1_ncell_3d
    real(kind=r_def), dimension(op_1_ncell_3d,ndf_as1_op_1__1,ndf_as2_op_1__1)\
, intent(in) :: op_1


  end subroutine columnwise_op_asm_same_fs_kernel_code

end module columnwise_op_asm_same_fs_kernel_mod
"""
    for line in expected.split("\n"):
        assert line in result, line


def test_cma_app_stub_gen():
    ''' Test the kernel-stub generator for a CMA apply kernel. This has
    two fields and one CMA operator as arguments.

    '''
    result = generate(os.path.join(BASE_PATH,
                                   "columnwise_op_app_kernel_mod.F90"),
                      api=TEST_API)

    expected = """\
module columnwise_op_app_kernel_mod
  implicit none
  public

  contains
  subroutine columnwise_op_app_kernel_code(cell, ncell_2d, \
field_1_as1_field_1__1, field_2_as2_field_2__1, cma_op_3, cma_op_3_nrow, \
cma_op_3_ncol, cma_op_3_bandwidth, cma_op_3_alpha, cma_op_3_beta, \
cma_op_3_gamma_m, cma_op_3_gamma_p, ndf_as1_field_1__1, undf_as1_field_1__1, \
map_as1_field_1__1, cma_indirection_map_as1_field_1__1, ndf_as2_field_2__1, \
undf_as2_field_2__1, map_as2_field_2__1, cma_indirection_map_as2_field_2__1)
    use constants_mod
    integer(kind=i_def), intent(in) :: ndf_as1_field_1__1
    integer(kind=i_def), dimension(ndf_as1_field_1__1), intent(in) :: \
map_as1_field_1__1
    integer(kind=i_def), intent(in) :: ndf_as2_field_2__1
    integer(kind=i_def), dimension(ndf_as2_field_2__1), intent(in) :: \
map_as2_field_2__1
    integer(kind=i_def), intent(in) :: cma_op_3_nrow
    integer(kind=i_def), dimension(cma_op_3_nrow), intent(in) :: \
cma_indirection_map_as1_field_1__1
    integer(kind=i_def), intent(in) :: cma_op_3_ncol
    integer(kind=i_def), dimension(cma_op_3_ncol), intent(in) :: \
cma_indirection_map_as2_field_2__1
    integer(kind=i_def), intent(in) :: undf_as1_field_1__1
    integer(kind=i_def), intent(in) :: undf_as2_field_2__1
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: ncell_2d
    integer(kind=i_def), intent(in) :: cma_op_3_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_3_alpha
    integer(kind=i_def), intent(in) :: cma_op_3_beta
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_p
    real(kind=r_def), dimension(cma_op_3_bandwidth,cma_op_3_nrow,\
ncell_2d), intent(in) :: cma_op_3
    real(kind=r_def), dimension(undf_as1_field_1__1), intent(inout) :: \
field_1_as1_field_1__1
    real(kind=r_def), dimension(undf_as2_field_2__1), intent(in) :: \
field_2_as2_field_2__1


  end subroutine columnwise_op_app_kernel_code

end module columnwise_op_app_kernel_mod
"""
    for line in expected.split("\n"):
        assert line in result, line


def test_cma_app_same_space_stub_gen():
    ''' Test the kernel-stub generator for a CMA apply kernel where the
    to/from function spaces of the CMA operator are the same. This kernel has
    two fields and one CMA operator as arguments.

    '''
    result = generate(os.path.join(BASE_PATH,
                                   "columnwise_op_app_same_fs_kernel_mod.F90"),
                      api=TEST_API)

    expected = """\
module columnwise_op_app_same_fs_kernel_mod
  implicit none
  public

  contains
  subroutine columnwise_op_app_same_fs_kernel_code(cell, ncell_2d, \
field_1_as2_field_1__1, field_2_as2_field_1__1, cma_op_3, cma_op_3_nrow, \
cma_op_3_bandwidth, cma_op_3_alpha, cma_op_3_beta, cma_op_3_gamma_m, \
cma_op_3_gamma_p, ndf_as2_field_1__1, undf_as2_field_1__1, \
map_as2_field_1__1, cma_indirection_map_as2_field_1__1)
    use constants_mod
    integer(kind=i_def), intent(in) :: ndf_as2_field_1__1
    integer(kind=i_def), dimension(ndf_as2_field_1__1), intent(in) :: \
map_as2_field_1__1
    integer(kind=i_def), intent(in) :: cma_op_3_nrow
    integer(kind=i_def), dimension(cma_op_3_nrow), intent(in) :: \
cma_indirection_map_as2_field_1__1
    integer(kind=i_def), intent(in) :: undf_as2_field_1__1
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: ncell_2d
    integer(kind=i_def), intent(in) :: cma_op_3_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_3_alpha
    integer(kind=i_def), intent(in) :: cma_op_3_beta
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_p
    real(kind=r_def), dimension(cma_op_3_bandwidth,cma_op_3_nrow,\
ncell_2d), intent(in) :: cma_op_3
    real(kind=r_def), dimension(undf_as2_field_1__1), intent(inout) :: \
field_1_as2_field_1__1
    real(kind=r_def), dimension(undf_as2_field_1__1), intent(in) :: \
field_2_as2_field_1__1


  end subroutine columnwise_op_app_same_fs_kernel_code

end module columnwise_op_app_same_fs_kernel_mod
"""
    for line in expected.split("\n"):
        assert line in result, line


def test_cma_mul_stub_gen():
    ''' Test the kernel-stub generator for a CMA matrix-matrix kernel '''
    result = generate(os.path.join(BASE_PATH,
                                   "columnwise_op_mul_kernel_mod.F90"),
                      api=TEST_API)

    expected = """\
module columnwise_op_mul_kernel_mod
  implicit none
  public

  contains
  subroutine columnwise_op_mul_kernel_code(cell, ncell_2d, cma_op_1, \
cma_op_1_nrow, cma_op_1_ncol, cma_op_1_bandwidth, cma_op_1_alpha, \
cma_op_1_beta, cma_op_1_gamma_m, cma_op_1_gamma_p, cma_op_2, cma_op_2_nrow, \
cma_op_2_ncol, cma_op_2_bandwidth, cma_op_2_alpha, cma_op_2_beta, \
cma_op_2_gamma_m, cma_op_2_gamma_p, cma_op_3, cma_op_3_nrow, cma_op_3_ncol, \
cma_op_3_bandwidth, cma_op_3_alpha, cma_op_3_beta, cma_op_3_gamma_m, \
cma_op_3_gamma_p)
    use constants_mod
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: cma_op_1_alpha
    integer(kind=i_def), intent(in) :: cma_op_1_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_1_beta
    integer(kind=i_def), intent(in) :: cma_op_1_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_1_gamma_p
    integer(kind=i_def), intent(in) :: cma_op_1_ncol
    integer(kind=i_def), intent(in) :: cma_op_1_nrow
    integer(kind=i_def), intent(in) :: cma_op_2_alpha
    integer(kind=i_def), intent(in) :: cma_op_2_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_2_beta
    integer(kind=i_def), intent(in) :: cma_op_2_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_2_gamma_p
    integer(kind=i_def), intent(in) :: cma_op_2_ncol
    integer(kind=i_def), intent(in) :: cma_op_2_nrow
    integer(kind=i_def), intent(in) :: cma_op_3_alpha
    integer(kind=i_def), intent(in) :: cma_op_3_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_3_beta
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_p
    integer(kind=i_def), intent(in) :: cma_op_3_ncol
    integer(kind=i_def), intent(in) :: cma_op_3_nrow
    integer(kind=i_def), intent(in) :: ncell_2d
    real(kind=r_def), dimension(cma_op_1_bandwidth,cma_op_1_nrow,ncell_2d)\
, intent(in) :: cma_op_1
    real(kind=r_def), dimension(cma_op_2_bandwidth,cma_op_2_nrow,ncell_2d)\
, intent(in) :: cma_op_2
    real(kind=r_def), dimension(cma_op_3_bandwidth,cma_op_3_nrow,ncell_2d)\
, intent(in) :: cma_op_3


  end subroutine columnwise_op_mul_kernel_code

end module columnwise_op_mul_kernel_mod
"""
    assert expected == result


def test_cma_mul_with_scalars_stub_gen():
    ''' Test the kernel-stub generator for a CMA matrix-matrix kernel that
    includes scalar arguments '''
    result = generate(
        os.path.join(BASE_PATH, "columnwise_op_mul_2scalars_kernel_mod.F90"),
        api=TEST_API)

    expected = """\
module columnwise_op_mul_2scalars_kernel_mod
  implicit none
  public

  contains
  subroutine columnwise_op_mul_2scalars_kernel_code(cell, ncell_2d, cma_op_1, \
cma_op_1_nrow, cma_op_1_ncol, cma_op_1_bandwidth, cma_op_1_alpha, \
cma_op_1_beta, cma_op_1_gamma_m, cma_op_1_gamma_p, rscalar_2, cma_op_3, \
cma_op_3_nrow, cma_op_3_ncol, cma_op_3_bandwidth, cma_op_3_alpha, \
cma_op_3_beta, cma_op_3_gamma_m, cma_op_3_gamma_p, rscalar_4, cma_op_5, \
cma_op_5_nrow, cma_op_5_ncol, cma_op_5_bandwidth, cma_op_5_alpha, \
cma_op_5_beta, cma_op_5_gamma_m, cma_op_5_gamma_p)
    use constants_mod
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: cma_op_1_alpha
    integer(kind=i_def), intent(in) :: cma_op_1_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_1_beta
    integer(kind=i_def), intent(in) :: cma_op_1_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_1_gamma_p
    integer(kind=i_def), intent(in) :: cma_op_1_ncol
    integer(kind=i_def), intent(in) :: cma_op_1_nrow
    integer(kind=i_def), intent(in) :: cma_op_3_alpha
    integer(kind=i_def), intent(in) :: cma_op_3_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_3_beta
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_3_gamma_p
    integer(kind=i_def), intent(in) :: cma_op_3_ncol
    integer(kind=i_def), intent(in) :: cma_op_3_nrow
    integer(kind=i_def), intent(in) :: cma_op_5_alpha
    integer(kind=i_def), intent(in) :: cma_op_5_bandwidth
    integer(kind=i_def), intent(in) :: cma_op_5_beta
    integer(kind=i_def), intent(in) :: cma_op_5_gamma_m
    integer(kind=i_def), intent(in) :: cma_op_5_gamma_p
    integer(kind=i_def), intent(in) :: cma_op_5_ncol
    integer(kind=i_def), intent(in) :: cma_op_5_nrow
    integer(kind=i_def), intent(in) :: ncell_2d
    real(kind=r_def), intent(in) :: rscalar_2
    real(kind=r_def), intent(in) :: rscalar_4
    real(kind=r_def), dimension(cma_op_1_bandwidth,cma_op_1_nrow,ncell_2d)\
, intent(in) :: cma_op_1
    real(kind=r_def), dimension(cma_op_3_bandwidth,cma_op_3_nrow,ncell_2d)\
, intent(in) :: cma_op_3
    real(kind=r_def), dimension(cma_op_5_bandwidth,cma_op_5_nrow,ncell_2d)\
, intent(in) :: cma_op_5


  end subroutine columnwise_op_mul_2scalars_kernel_code

end module columnwise_op_mul_2scalars_kernel_mod
"""
    assert expected == result
