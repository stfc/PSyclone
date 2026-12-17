# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

''' Module containing py.test tests for functionality related to
quadrature in the LFRic API '''


import os

import pytest

from psyclone.configuration import Config
from psyclone.domain.common.kernel import Kernel
from psyclone.domain.lfric import LFRicConstants, LFRicKern
from psyclone.domain.lfric.kernel import LFRicKernelMetadata
from psyclone.errors import InternalError
from psyclone.lfric import LFRicBasisFunctions, qr_basis_alloc_args
from psyclone.parse.algorithm import KernelCall, parse
from psyclone.psyGen import CodedKern, PSyFactory
from psyclone.psyir.symbols import DataSymbol, ScalarType, SymbolTable
from psyclone.tests.lfric_build import LFRicBuild

# constants
BASE_PATH = os.path.join(os.path.dirname(os.path.abspath(__file__)),
                         "test_files", "lfric")
API = "lfric"


@pytest.fixture(scope="function", autouse=True)
def setup():
    '''Make sure that all tests here use lfric as API.'''
    Config.get().api = "lfric"


def test_field_xyoz(tmpdir):
    ''' Tests that a call, with a set of fields requiring XYoZ
    quadrature, produces correct code.

    '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.0_single_invoke_xyoz_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=True).create(invoke_info)
    generated_code = str(psy.gen)

    module_declns = (
        "  use field_mod, only : field_proxy_type, field_type\n"
        "  use constants_mod, only : i_def, r_def\n"
        "  use testkern_qr_mod, only : testkern_qr_code\n"
    )
    assert module_declns in generated_code

    assert (
        "  subroutine invoke_0_testkern_qr_type(f1, f2, m1, a, m2, istp,"
        " qr)\n"
        "    use quadrature_xyoz_mod, only : quadrature_xyoz_proxy_type, "
        "quadrature_xyoz_type\n"
        "    use mesh_mod, only : mesh_type\n"
        "    use function_space_mod, only : BASIS, DIFF_BASIS\n"
        in generated_code)
    assert ("""
    integer(kind=i_def) :: cell
    integer(kind=i_def) :: diff_dim_w2
    integer(kind=i_def) :: diff_dim_w3
    integer(kind=i_def) :: dim_w1
    integer(kind=i_def) :: dim_w3
    integer(kind=i_def) :: loop0_start
    integer(kind=i_def) :: loop0_stop
    integer(kind=i_def) :: max_halo_depth_mesh
    integer(kind=i_def) :: ndf_w1
    integer(kind=i_def) :: ndf_w2
    integer(kind=i_def) :: ndf_w3
    integer(kind=i_def) :: nlayers_f1
    integer(kind=i_def) :: np_xy_qr
    integer(kind=i_def) :: np_z_qr
    integer(kind=i_def) :: undf_w1
    integer(kind=i_def) :: undf_w2
    integer(kind=i_def) :: undf_w3
    integer(kind=i_def), intent(in) :: istp
    integer(kind=i_def), pointer :: map_w1(:,:) => null()
    integer(kind=i_def), pointer :: map_w2(:,:) => null()
    integer(kind=i_def), pointer :: map_w3(:,:) => null()
    real(kind=r_def), allocatable :: basis_w1_qr(:,:,:,:)
    real(kind=r_def), allocatable :: basis_w3_qr(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w2_qr(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w3_qr(:,:,:,:)
    real(kind=r_def), intent(in) :: a
    real(kind=r_def), pointer :: weights_xy_qr(:) => null()
    real(kind=r_def), pointer :: weights_z_qr(:) => null()
    real(kind=r_def), pointer, dimension(:) :: f1_data => null()
    real(kind=r_def), pointer, dimension(:) :: f2_data => null()
    real(kind=r_def), pointer, dimension(:) :: m1_data => null()
    real(kind=r_def), pointer, dimension(:) :: m2_data => null()
    type(field_proxy_type) :: f1_proxy
    type(field_proxy_type) :: f2_proxy
    type(field_proxy_type) :: m1_proxy
    type(field_proxy_type) :: m2_proxy
    type(field_type), intent(in) :: f1
    type(field_type), intent(in) :: f2
    type(field_type), intent(in) :: m1
    type(field_type), intent(in) :: m2
    type(mesh_type), pointer :: mesh => null()
    type(quadrature_xyoz_proxy_type) :: qr_proxy
    type(quadrature_xyoz_type), intent(in) :: qr
""" in generated_code)
    init_output = (
        "\n"
        "    ! Initialise field and/or operator proxies\n"
        "    f1_proxy = f1%get_proxy()\n"
        "    f1_data => f1_proxy%data\n"
        "    f2_proxy = f2%get_proxy()\n"
        "    f2_data => f2_proxy%data\n"
        "    m1_proxy = m1%get_proxy()\n"
        "    m1_data => m1_proxy%data\n"
        "    m2_proxy = m2%get_proxy()\n"
        "    m2_data => m2_proxy%data\n"
        "\n"
        "    ! Initialise number of layers\n"
        "    nlayers_f1 = f1_proxy%vspace%get_nlayers()\n"
        "\n"
        "    ! Create a mesh object\n"
        "    mesh => f1_proxy%vspace%get_mesh()\n"
        "    max_halo_depth_mesh = mesh%get_halo_depth()\n"
        "\n"
        "    ! Look-up dofmaps for each function space\n"
        "    map_w1 => f1_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2 => f2_proxy%vspace%get_whole_dofmap()\n"
        "    map_w3 => m2_proxy%vspace%get_whole_dofmap()\n"
        "\n"
        "    ! Initialise number of DoFs for w1\n"
        "    ndf_w1 = f1_proxy%vspace%get_ndf()\n"
        "    undf_w1 = f1_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2\n"
        "    ndf_w2 = f2_proxy%vspace%get_ndf()\n"
        "    undf_w2 = f2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w3\n"
        "    ndf_w3 = m2_proxy%vspace%get_ndf()\n"
        "    undf_w3 = m2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Look-up quadrature variables\n"
        "    qr_proxy = qr%get_quadrature_proxy()\n"
        "    np_xy_qr = qr_proxy%np_xy\n"
        "    np_z_qr = qr_proxy%np_z\n"
        "    weights_xy_qr => qr_proxy%weights_xy\n"
        "    weights_z_qr => qr_proxy%weights_z\n")
    assert init_output in generated_code
    compute_output = (
        "\n"
        "    ! Allocate basis/diff-basis arrays\n"
        "    dim_w1 = f1_proxy%vspace%get_dim_space()\n"
        "    diff_dim_w2 = f2_proxy%vspace%get_dim_space_diff()\n"
        "    dim_w3 = m2_proxy%vspace%get_dim_space()\n"
        "    diff_dim_w3 = m2_proxy%vspace%get_dim_space_diff()\n"
        "    ALLOCATE(basis_w1_qr(dim_w1,ndf_w1,np_xy_qr,np_z_qr))\n"
        "    ALLOCATE(diff_basis_w2_qr(diff_dim_w2,ndf_w2,np_xy_qr,"
        "np_z_qr))\n"
        "    ALLOCATE(basis_w3_qr(dim_w3,ndf_w3,np_xy_qr,np_z_qr))\n"
        "    ALLOCATE(diff_basis_w3_qr(diff_dim_w3,ndf_w3,np_xy_qr,"
        "np_z_qr))\n"
        "\n"
        "    ! Compute basis/diff-basis arrays\n"
        "    call qr%compute_function(BASIS, f1_proxy%vspace, dim_w1, "
        "ndf_w1, basis_w1_qr)\n"
        "    call qr%compute_function(DIFF_BASIS, f2_proxy%vspace, "
        "diff_dim_w2, ndf_w2, diff_basis_w2_qr)\n"
        "    call qr%compute_function(BASIS, m2_proxy%vspace, dim_w3, "
        "ndf_w3, basis_w3_qr)\n"
        "    call qr%compute_function(DIFF_BASIS, m2_proxy%vspace, "
        "diff_dim_w3, ndf_w3, diff_basis_w3_qr)\n"
        "\n"
        "    ! Set-up all of the loop bounds\n"
        "    loop0_start = 1\n"
        "    loop0_stop = mesh%get_last_halo_cell(1)\n"
        "\n"
        "    ! Call kernels and communication routines\n"
        "    if (f1_proxy%is_dirty(depth=1)) then\n"
        "      call f1_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (f2_proxy%is_dirty(depth=1)) then\n"
        "      call f2_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m1_proxy%is_dirty(depth=1)) then\n"
        "      call m1_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m2_proxy%is_dirty(depth=1)) then\n"
        "      call m2_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    do cell = loop0_start, loop0_stop, 1\n"
        "      call testkern_qr_code(nlayers_f1, f1_data, f2_data, "
        "m1_data, a, m2_data, istp, ndf_w1, undf_w1, "
        "map_w1(:,cell), basis_w1_qr, ndf_w2, undf_w2, map_w2(:,cell), "
        "diff_basis_w2_qr, ndf_w3, undf_w3, map_w3(:,cell), basis_w3_qr, "
        "diff_basis_w3_qr, np_xy_qr, np_z_qr, weights_xy_qr, weights_z_qr)\n"
        "    enddo\n"
        "\n"
        "    ! Set halos dirty/clean for fields modified in the above loop(s)"
        "\n"
        "    call f1_proxy%set_dirty()\n"
        "\n"
        "    ! Deallocate basis arrays\n"
        "    DEALLOCATE(basis_w1_qr, basis_w3_qr, diff_basis_w2_qr, "
        "diff_basis_w3_qr)\n"
        "\n"
        "  end subroutine invoke_0_testkern_qr_type"
    )
    assert compute_output in generated_code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_edge_qr(tmpdir, dist_mem):
    ''' Check that we generate correct code when a kernel specifies
    that it requires edge quadrature. '''
    _, invoke_info = parse(os.path.join(BASE_PATH, "1.1.5_edge_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=dist_mem).create(invoke_info)
    assert LFRicBuild(tmpdir).code_compiles(psy)
    code = str(psy.gen).lower()

    assert ("use quadrature_edge_mod, only : quadrature_edge_proxy_type, "
            "quadrature_edge_type\n" in code)
    assert "type(quadrature_edge_type), intent(in) :: qr\n" in code
    assert "integer(kind=i_def) :: np_xyz_qr" in code
    assert "integer(kind=i_def) :: nedges_qr" in code
    assert (
        "    qr_proxy = qr%get_quadrature_proxy()\n"
        "    np_xyz_qr = qr_proxy%np_xyz\n"
        "    nedges_qr = qr_proxy%nedges\n"
        "    weights_xyz_qr => qr_proxy%weights_xyz\n" in code)

    assert (
        "    ! compute basis/diff-basis arrays\n"
        "    call qr%compute_function(basis, f1_proxy%vspace, dim_w1, "
        "ndf_w1, basis_w1_qr)\n"
        "    call qr%compute_function(diff_basis, f2_proxy%vspace, "
        "diff_dim_w2, ndf_w2, diff_basis_w2_qr)\n"
        "    call qr%compute_function(basis, m2_proxy%vspace, dim_w3, "
        "ndf_w3, basis_w3_qr)\n"
        "    call qr%compute_function(diff_basis, m2_proxy%vspace, "
        "diff_dim_w3, ndf_w3, diff_basis_w3_qr)\n" in code)

    assert ("call testkern_qr_edges_code(nlayers_f1, f1_data, "
            "f2_data, m1_data, a, m2_data, istp, "
            "ndf_w1, undf_w1, map_w1(:,cell), basis_w1_qr, ndf_w2, undf_w2, "
            "map_w2(:,cell), diff_basis_w2_qr, ndf_w3, undf_w3, "
            "map_w3(:,cell), basis_w3_qr, diff_basis_w3_qr, nedges_qr, "
            "np_xyz_qr, weights_xyz_qr)" in code)


def test_face_qr(tmpdir, dist_mem):
    ''' Check that we generate correct code when a kernel specifies
    that it requires face quadrature.

    '''
    _, invoke_info = parse(os.path.join(BASE_PATH, "1.1.6_face_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=dist_mem).create(invoke_info)
    generated_code = str(psy.gen)

    module_declns = (
        "  use field_mod, only : field_proxy_type, field_type\n"
        "  use testkern_qr_faces_mod, only : testkern_qr_faces_code\n"
        "  use constants_mod, only : r_def\n")
    assert module_declns in generated_code

    output_decls = ("    use quadrature_face_mod, only : "
                    "quadrature_face_proxy_type, quadrature_face_type\n")
    if dist_mem:
        output_decls += "    use mesh_mod, only : mesh_type\n"
    output_decls += (
        "    use function_space_mod, only : BASIS, DIFF_BASIS\n")
    assert output_decls in generated_code
    assert """\
    integer(kind=i_def) :: diff_dim_w2
    integer(kind=i_def) :: diff_dim_w3
    integer(kind=i_def) :: dim_w1
    integer(kind=i_def) :: dim_w3
    integer(kind=i_def) :: loop0_start
    integer(kind=i_def) :: loop0_stop""" in generated_code

    if dist_mem:
        assert "type(mesh_type), pointer :: mesh => null()\n" in generated_code
        assert "integer(kind=i_def) :: max_halo_depth_mesh" in generated_code

    assert """\
    integer(kind=i_def) :: ndf_w1
    integer(kind=i_def) :: ndf_w2
    integer(kind=i_def) :: ndf_w3
    integer(kind=i_def) :: nfaces_qr
    integer(kind=i_def) :: nlayers_f1
    integer(kind=i_def) :: np_xyz_qr
    integer(kind=i_def) :: undf_w1
    integer(kind=i_def) :: undf_w2
    integer(kind=i_def) :: undf_w3
    integer(kind=i_def), pointer :: map_w1(:,:) => null()
    integer(kind=i_def), pointer :: map_w2(:,:) => null()
    integer(kind=i_def), pointer :: map_w3(:,:) => null()
    real(kind=r_def), allocatable :: basis_w1_qr(:,:,:,:)
    real(kind=r_def), allocatable :: basis_w3_qr(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w2_qr(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w3_qr(:,:,:,:)
    real(kind=r_def), pointer, dimension(:) :: f1_data => null()
    real(kind=r_def), pointer, dimension(:) :: f2_data => null()
    real(kind=r_def), pointer, dimension(:) :: m1_data => null()
    real(kind=r_def), pointer, dimension(:) :: m2_data => null()
    real(kind=r_def), pointer, dimension(:,:) :: weights_xyz_qr => null()

    type(field_proxy_type) :: f1_proxy
    type(field_proxy_type) :: f2_proxy
    type(field_proxy_type) :: m1_proxy
    type(field_proxy_type) :: m2_proxy
    type(field_type), intent(in) :: f1
    type(field_type), intent(in) :: f2
    type(field_type), intent(in) :: m1
    type(field_type), intent(in) :: m2""" in generated_code

    assert """\
    type(quadrature_face_proxy_type) :: qr_proxy
    type(quadrature_face_type), intent(in) :: qr""" in generated_code

    init_output = (
        "\n"
        "    ! Initialise field and/or operator proxies\n"
        "    f1_proxy = f1%get_proxy()\n"
        "    f1_data => f1_proxy%data\n"
        "    f2_proxy = f2%get_proxy()\n"
        "    f2_data => f2_proxy%data\n"
        "    m1_proxy = m1%get_proxy()\n"
        "    m1_data => m1_proxy%data\n"
        "    m2_proxy = m2%get_proxy()\n"
        "    m2_data => m2_proxy%data\n"
        "\n"
        "    ! Initialise number of layers\n"
        "    nlayers_f1 = f1_proxy%vspace%get_nlayers()\n"
        "\n")
    if dist_mem:
        init_output += ("    ! Create a mesh object\n"
                        "    mesh => f1_proxy%vspace%get_mesh()\n"
                        "    max_halo_depth_mesh = mesh%get_halo_depth()\n"
                        "\n")
    init_output += (
        "    ! Look-up dofmaps for each function space\n"
        "    map_w1 => f1_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2 => f2_proxy%vspace%get_whole_dofmap()\n"
        "    map_w3 => m2_proxy%vspace%get_whole_dofmap()\n"
        "\n"
        "    ! Initialise number of DoFs for w1\n"
        "    ndf_w1 = f1_proxy%vspace%get_ndf()\n"
        "    undf_w1 = f1_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2\n"
        "    ndf_w2 = f2_proxy%vspace%get_ndf()\n"
        "    undf_w2 = f2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w3\n"
        "    ndf_w3 = m2_proxy%vspace%get_ndf()\n"
        "    undf_w3 = m2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Look-up quadrature variables\n"
        "    qr_proxy = qr%get_quadrature_proxy()\n"
        "    np_xyz_qr = qr_proxy%np_xyz\n"
        "    nfaces_qr = qr_proxy%nfaces\n"
        "    weights_xyz_qr => qr_proxy%weights_xyz\n")
    assert init_output in generated_code
    init_output2 = (
        "\n"
        "    ! Allocate basis/diff-basis arrays\n"
        "    dim_w1 = f1_proxy%vspace%get_dim_space()\n"
        "    diff_dim_w2 = f2_proxy%vspace%get_dim_space_diff()\n"
        "    dim_w3 = m2_proxy%vspace%get_dim_space()\n"
        "    diff_dim_w3 = m2_proxy%vspace%get_dim_space_diff()\n"
        "    ALLOCATE(basis_w1_qr(dim_w1,ndf_w1,np_xyz_qr,nfaces_qr))\n"
        "    ALLOCATE(diff_basis_w2_qr(diff_dim_w2,ndf_w2,np_xyz_qr,"
        "nfaces_qr))\n"
        "    ALLOCATE(basis_w3_qr(dim_w3,ndf_w3,np_xyz_qr,nfaces_qr))\n"
        "    ALLOCATE(diff_basis_w3_qr(diff_dim_w3,ndf_w3,np_xyz_qr,"
        "nfaces_qr))\n"
        "\n"
        "    ! Compute basis/diff-basis arrays\n"
        "    call qr%compute_function(BASIS, f1_proxy%vspace, dim_w1, "
        "ndf_w1, basis_w1_qr)\n"
        "    call qr%compute_function(DIFF_BASIS, f2_proxy%vspace, "
        "diff_dim_w2, ndf_w2, diff_basis_w2_qr)\n"
        "    call qr%compute_function(BASIS, m2_proxy%vspace, dim_w3, "
        "ndf_w3, basis_w3_qr)\n"
        "    call qr%compute_function(DIFF_BASIS, m2_proxy%vspace, "
        "diff_dim_w3, ndf_w3, diff_basis_w3_qr)\n"
        "\n"
        "    ! Set-up all of the loop bounds\n"
        "    loop0_start = 1\n")
    if dist_mem:
        init_output2 += (
            "    loop0_stop = mesh%get_last_halo_cell(1)\n"
            "\n"
            "    ! Call kernels and communication routines\n"
            "    if (f1_proxy%is_dirty(depth=1)) then\n"
            "      call f1_proxy%halo_exchange(depth=1)\n"
            "    end if\n"
            "    if (f2_proxy%is_dirty(depth=1)) then\n"
            "      call f2_proxy%halo_exchange(depth=1)\n"
            "    end if\n"
            "    if (m1_proxy%is_dirty(depth=1)) then\n"
            "      call m1_proxy%halo_exchange(depth=1)\n"
            "    end if\n"
            "    if (m2_proxy%is_dirty(depth=1)) then\n"
            "      call m2_proxy%halo_exchange(depth=1)\n"
            "    end if\n")
    else:
        init_output2 += (
            "    loop0_stop = f1_proxy%vspace%get_ncell()\n"
            "\n"
            "    ! Call kernels\n")
    assert init_output2 in generated_code

    compute_output = (
        "    do cell = loop0_start, loop0_stop, 1\n"
        "      call testkern_qr_faces_code(nlayers_f1, f1_data, f2_data, "
        "m1_data, m2_data, ndf_w1, undf_w1, "
        "map_w1(:,cell), basis_w1_qr, ndf_w2, undf_w2, map_w2(:,cell), "
        "diff_basis_w2_qr, ndf_w3, undf_w3, map_w3(:,cell), basis_w3_qr, "
        "diff_basis_w3_qr, nfaces_qr, np_xyz_qr, weights_xyz_qr)\n"
        "    enddo\n")
    if dist_mem:
        compute_output += (
            "\n"
            "    ! Set halos dirty/clean for fields modified in the above "
            "loop(s)\n"
            "    call f1_proxy%set_dirty()\n")
    compute_output += (
        "\n"
        "    ! Deallocate basis arrays\n"
        "    DEALLOCATE(basis_w1_qr, basis_w3_qr, diff_basis_w2_qr, "
        "diff_basis_w3_qr)\n"
        "\n"
        "  end subroutine invoke_0_testkern_qr_faces_type"
    )
    assert compute_output in generated_code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_face_and_edge_qr(dist_mem, tmpdir):
    ''' Check that we can handle a kernel that requires two types of
    quadrature. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.7_face_and_edge_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)

    # Check that the qr-related variables are all declared
    assert "type(quadrature_face_type), intent(in) :: qr_face\n" in code
    assert "type(quadrature_edge_type), intent(in) :: qr_edge\n" in code
    assert """
    real(kind=r_def), allocatable :: basis_w1_qr_edge(:,:,:,:)
    real(kind=r_def), allocatable :: basis_w1_qr_face(:,:,:,:)
    real(kind=r_def), allocatable :: basis_w3_qr_edge(:,:,:,:)
    real(kind=r_def), allocatable :: basis_w3_qr_face(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w2_qr_edge(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w2_qr_face(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w3_qr_edge(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_w3_qr_face(:,:,:,:)
""" in code

    assert """
    type(quadrature_edge_proxy_type) :: qr_edge_proxy
    type(quadrature_edge_type), intent(in) :: qr_edge
    type(quadrature_face_proxy_type) :: qr_face_proxy
    type(quadrature_face_type), intent(in) :: qr_face""" in code

    assert """
    integer(kind=i_def) :: nedges_qr_edge
    integer(kind=i_def) :: nfaces_qr_face
    integer(kind=i_def) :: nlayers_f1
    integer(kind=i_def) :: np_xyz_qr_edge
    integer(kind=i_def) :: np_xyz_qr_face""" in code

    assert """\
    real(kind=r_def), pointer, dimension(:,:) :: weights_xyz_qr_edge => null()

    real(kind=r_def), pointer, dimension(:,:) :: weights_xyz_qr_face => null()
""" in code

    # Allocation and computation of (some of) the basis functions
    assert """
    ! Allocate basis/diff-basis arrays
    dim_w1 = f1_proxy%vspace%get_dim_space()
    diff_dim_w2 = f2_proxy%vspace%get_dim_space_diff()
    dim_w3 = m2_proxy%vspace%get_dim_space()
    diff_dim_w3 = m2_proxy%vspace%get_dim_space_diff()
    ALLOCATE(basis_w1_qr_face(dim_w1,ndf_w1,np_xyz_qr_face,nfaces_qr_face))
    ALLOCATE(basis_w1_qr_edge(dim_w1,ndf_w1,np_xyz_qr_edge,nedges_qr_edge))
    ALLOCATE(diff_basis_w2_qr_face(diff_dim_w2,ndf_w2,np_xyz_qr_face,\
nfaces_qr_face))
    ALLOCATE(diff_basis_w2_qr_edge(diff_dim_w2,ndf_w2,np_xyz_qr_edge,\
nedges_qr_edge))
    ALLOCATE(basis_w3_qr_face(dim_w3,ndf_w3,np_xyz_qr_face,nfaces_qr_face))
    ALLOCATE(diff_basis_w3_qr_face(diff_dim_w3,ndf_w3,np_xyz_qr_face,\
nfaces_qr_face))
    ALLOCATE(basis_w3_qr_edge(dim_w3,ndf_w3,np_xyz_qr_edge,nedges_qr_edge))
    ALLOCATE(diff_basis_w3_qr_edge(diff_dim_w3,ndf_w3,np_xyz_qr_edge,\
nedges_qr_edge))""" in code

    assert ("    call qr_face%compute_function(BASIS, m2_proxy%vspace, "
            "dim_w3, ndf_w3, basis_w3_qr_face)\n"
            "    call qr_face%compute_function(DIFF_BASIS, m2_proxy%vspace, "
            "diff_dim_w3, ndf_w3, diff_basis_w3_qr_face)\n"
            "    call qr_edge%compute_function(BASIS, m2_proxy%vspace, "
            "dim_w3, ndf_w3, basis_w3_qr_edge)\n"
            "    call qr_edge%compute_function(DIFF_BASIS, m2_proxy%vspace, "
            "diff_dim_w3, ndf_w3, diff_basis_w3_qr_edge)\n" in code)
    # Check that the kernel call itself is correct
    assert (
        "call testkern_2qr_code(nlayers_f1, f1_data, f2_data, "
        "m1_data, m2_data, "
        "ndf_w1, undf_w1, map_w1(:,cell), basis_w1_qr_face, basis_w1_qr_edge, "
        "ndf_w2, undf_w2, map_w2(:,cell), diff_basis_w2_qr_face, "
        "diff_basis_w2_qr_edge, "
        "ndf_w3, undf_w3, map_w3(:,cell), basis_w3_qr_face, basis_w3_qr_edge, "
        "diff_basis_w3_qr_face, diff_basis_w3_qr_edge, "
        "nfaces_qr_face, np_xyz_qr_face, weights_xyz_qr_face, "
        "nedges_qr_edge, np_xyz_qr_edge, weights_xyz_qr_edge)" in code)
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_field_qr_deref(tmpdir):
    ''' Tests that a call, with a set of fields requiring
    quadrature, produces correct code when the quadrature is supplied as the
    component of a derived type. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.1_single_invoke_qr_deref.f90"),
                           api="lfric")
    for dist_mem in [True, False]:
        psy = PSyFactory("lfric",
                         distributed_memory=dist_mem).create(invoke_info)

        assert LFRicBuild(tmpdir).code_compiles(psy)
        gen = str(psy.gen)

        assert (
            "  subroutine invoke_0_testkern_qr_type(f1, f2, m1, a, m2, istp,"
            " unit_cube_qr_xyoz)\n" in gen)
        assert ("type(quadrature_xyoz_type), intent(in) :: unit_cube_qr_xyoz"
                in gen)


def test_internal_qr_err(monkeypatch):
    ''' Check that internal error for unrecognised QR type is raised
    as expected '''
    # Monkeypatch the list of valid quadrature and evaluator shapes so we
    # get past some of the earlier checks
    LFRicConstants()
    monkeypatch.setattr(LFRicConstants, "VALID_EVALUATOR_SHAPES",
                        value=["gh_quadrature_xyz", "gh_quadrature_xyoz",
                               "gh_quadrature_xoyoz", "gh_quadrature_wrong"])
    monkeypatch.setattr(LFRicConstants, "VALID_QUADRATURE_SHAPES",
                        value=["gh_quadrature_xyz", "gh_quadrature_xyoz",
                               "gh_quadrature_xoyoz", "gh_quadrature_wrong"])
    _, invoke_info = parse(os.path.join(BASE_PATH, "1.1.4_wrong_qr_shape.f90"),
                           api=API)
    with pytest.raises(InternalError) as excinfo:
        _ = PSyFactory(API).create(invoke_info)
    assert ("internal error: Unsupported quadrature shape "
            "('gh_quadrature_wrong') found" in str(excinfo.value))


def test_lfricbasisfunctions(monkeypatch):
    ''' Check that we raise internal errors as required. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.0_single_invoke_xyoz_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=False).create(invoke_info)
    # Get hold of an LFRicBasisFunctions object
    evaluator = psy.invokes.invoke_list[0].evaluators

    # Test the error check in lfric.qr_basis_alloc_args() by passing in a
    # dictionary containing an invalid shape entry
    basis_dict = {"shape": "gh_wrong_shape"}
    with pytest.raises(InternalError) as excinfo:
        _ = qr_basis_alloc_args(SymbolTable(), "size1", basis_dict)
    assert ("Unrecognised shape ('gh_wrong_shape') specified "
            in str(excinfo.value))

    # Monkey-patch it so that it doesn't have any quadrature args
    monkeypatch.setattr(evaluator, "_qr_vars", value=[])
    # Check that calling the various _initialise_... routines does nothing.
    # We pass parent=None so that if any of the routines get beyond the
    # initial check then they will fail.
    evaluator._initialise_xyz_qr(None)
    evaluator._initialise_xyoz_qr(None)
    evaluator._initialise_xoyoz_qr(None)
    evaluator._initialise_face_or_edge_qr(None, "face")
    evaluator._initialise_face_or_edge_qr(None, "edge")

    with pytest.raises(InternalError) as err:
        evaluator._initialise_face_or_edge_qr(None, "Face")
    assert ("qr_type argument must be either 'face' or 'edge' but got: "
            "'Face'" in str(err.value))

    # Check that the constructor raises an internal error if it encounters
    # a shape it doesn't recognise
    invoke = psy.invokes.invoke_list[0]
    sched = invoke.schedule
    call = sched.children[0].loop_body[0]
    assert isinstance(call, LFRicKern)
    monkeypatch.setattr(call, "_eval_shapes", ["not-a-shape"])
    with pytest.raises(InternalError) as err:
        _ = LFRicBasisFunctions(invoke)
    assert "Unrecognised evaluator shape: 'not-a-shape'" in str(err.value)


def test_lfricbasisfns_setup(monkeypatch):
    ''' Check that LFRicInvokeBasisFns._setup_basis_fns_for_call() raises an
     internal error if an unrecognised evaluator shape is encountered or
    if it is passed something other than a Kernel object. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.0_single_invoke_xyoz_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=False).create(invoke_info)
    sched = psy.invokes.invoke_list[0].schedule
    call = sched.children[0].loop_body[0]
    assert isinstance(call, LFRicKern)
    dinf = LFRicBasisFunctions(psy.invokes.invoke_list[0])
    # Now we've created an LFRicBasisFunctions object, monkeypatch the call
    # to have the wrong shape and try and call setup_basis_fns_for_call()
    monkeypatch.setattr(call, "_eval_shapes", ["not-a-shape"])
    with pytest.raises(InternalError) as err:
        dinf._setup_basis_fns_for_call(call)
    assert "Unrecognised evaluator shape: 'not-a-shape'" in str(err.value)
    # Check that we get the expected error if the method is passed
    # something that is not a Kernel call
    with pytest.raises(InternalError) as err:
        dinf._setup_basis_fns_for_call("call")
    assert "Expected an LFRicKern object but got: " in str(err.value)


def test_lfricbasisfns_initialise(monkeypatch):
    ''' Check that the LFRicBasisFunctions.initialise() method
    raises the expected InternalErrors. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.0_single_invoke_xyoz_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=False).create(invoke_info)
    dinf = LFRicBasisFunctions(psy.invokes.invoke_list[0])
    # Break the shape of the first basis function
    dinf._basis_fns[0]["shape"] = "not-a-shape"
    with pytest.raises(InternalError) as err:
        dinf.initialise(0)
    assert ("Unrecognised evaluator shape: 'not-a-shape'. Should be "
            "one of " in str(err.value))
    # Break the internal list of basis functions
    monkeypatch.setattr(dinf, "_basis_fns",
                        [{'type': 'not-a-type',
                          'fspace': dinf._basis_fns[0]["fspace"]}])
    with pytest.raises(InternalError) as err:
        dinf.initialise(0)
    assert ("Unrecognised type of basis function: 'not-a-type'. Should be "
            "either 'basis' or 'diff-basis'" in str(err.value))


def test_lfricbasisfns_compute(monkeypatch):
    ''' Check that the LFRicBasisFunctions._compute_basis_fns() method
    raises the expected InternalErrors if an unrecognised type or shape of
    basis function is encountered. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.0_single_invoke_xyoz_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=False).create(invoke_info)
    dinf = LFRicBasisFunctions(psy.invokes.invoke_list[0])
    # Add an expected symbol to the internal table.
    dinf.symtab.add(DataSymbol("dim1", ScalarType.integer_type()),
                    tag="dim:w1")
    # First supply an invalid shape for one of the basis functions
    dinf._basis_fns[0]["shape"] = "not-a-shape"
    with pytest.raises(InternalError) as err:
        dinf._compute_basis_fns(0)
    assert ("Unrecognised shape 'not-a-shape' specified for basis function. "
            "Should be one of: ['gh_quadrature_xyoz', "
            in str(err.value))
    # Now supply an invalid type for one of the basis functions
    monkeypatch.setattr(dinf, "_basis_fns",
                        [{'type': 'not-a-type',
                          'fspace': dinf._basis_fns[0]["fspace"]}])
    with pytest.raises(InternalError) as err:
        dinf._compute_basis_fns(0)
    assert ("Unrecognised type of basis function: 'not-a-type'. Expected "
            "one of 'basis' or 'diff-basis'" in str(err.value))


def test_lfricbasisfns_dealloc(monkeypatch):
    ''' Check that the LFRicBasisFunctions.deallocate() method
    raises the expected InternalError if an unrecognised type of
    basis function is encountered. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.0_single_invoke_xyoz_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=False).create(invoke_info)
    sched = psy.invokes.invoke_list[0].schedule
    call = sched.children[0].loop_body[0]
    assert isinstance(call, LFRicKern)
    dinf = LFRicBasisFunctions(psy.invokes.invoke_list[0])
    # Supply an invalid type for one of the basis functions
    monkeypatch.setattr(dinf, "_basis_fns", [{'type': 'not-a-type'}])
    with pytest.raises(InternalError) as err:
        dinf.deallocate()
    assert ("Unrecognised type of basis function: 'not-a-type'. Should be "
            "one of 'basis' or 'diff-basis'" in str(err.value))


def test_lfrickern_setup(monkeypatch, fortran_reader):
    ''' Check that internal-consistency checks in LFRicKern._setup() work
    as expected. '''
    _, invoke_info = parse(os.path.join(BASE_PATH,
                                        "1.1.0_single_invoke_xyoz_qr.f90"),
                           api=API)
    psy = PSyFactory(API, distributed_memory=True).create(invoke_info)
    # Get hold of an LFRicKern object
    schedule = psy.invokes.invoke_list[0].schedule
    kern = schedule.children[4].loop_body[0]
    # Monkeypatch a couple of __init__ routines so that we can get past
    # them in the _setup() routine.
    monkeypatch.setattr(CodedKern, "__init__",
                        lambda me, ktype, kcall, parent, check: None)
    monkeypatch.setattr(KernelCall, "__init__",
                        lambda me, mname, ktype, args: None)
    # Break the shape of the quadrature for this kernel
    monkeypatch.setattr(kern, "_eval_shapes", value=["gh_wrong_shape"])
    # Rather than try and mock-up an LFRicKernelMetadata object, it's easier
    # to make one properly by parsing the kernel code.
    psyir = fortran_reader.psyir_from_file(
        os.path.join(BASE_PATH, "testkern_qr_mod.F90"))
    kernel = Kernel.create_from_psyir(LFRicKernelMetadata, psyir)
    # Finally, call the _setup() method
    with pytest.raises(InternalError) as excinfo:
        kern._setup(kernel, "my module", None, None)
    assert ("Evaluator shape(s) ['gh_wrong_shape'] is/are not "
            "recognised" in str(excinfo.value))


BASIS = '''
module dummy_mod
  type, extends(kernel_type) :: dummy_type
     type(arg_type), dimension(12) :: meta_args =                    &
          (/ arg_type(gh_field,    gh_real, gh_inc,       w0),       &
             arg_type(gh_operator, gh_real, gh_readwrite, w1, w1),   &
             arg_type(gh_field,    gh_real, gh_read,      w2),       &
             arg_type(gh_operator, gh_real, gh_write,     w3, w3),   &
             arg_type(gh_field,    gh_real, gh_write,     wtheta),   &
             arg_type(gh_operator, gh_real, gh_readwrite, w2h, w2h), &
             arg_type(gh_field,    gh_real, gh_read,      w2v),      &
             arg_type(gh_operator, gh_real, gh_readwrite, w2broken,  &
                                                          w2broken), &
             arg_type(gh_field,    gh_real, gh_read,      wchi),     &
             arg_type(gh_operator, gh_real, gh_write,     w2trace,   &
                                                          w2trace),  &
             arg_type(gh_field,    gh_real, gh_inc,       w2htrace), &
             arg_type(gh_operator, gh_real, gh_read,      w2vtrace,  &
                                                          w2vtrace)  &
           /)
     type(func_type), dimension(12) :: meta_funcs = &
          (/ func_type(w0, gh_basis),       &
             func_type(w1, gh_basis),       &
             func_type(w2, gh_basis),       &
             func_type(w3, gh_basis),       &
             func_type(wtheta, gh_basis),   &
             func_type(w2h, gh_basis),      &
             func_type(w2v, gh_basis),      &
             func_type(w2broken, gh_basis), &
             func_type(wchi, gh_basis),     &
             func_type(w2trace, gh_basis),  &
             func_type(w2htrace, gh_basis), &
             func_type(w2vtrace, gh_basis)  &
           /)
     integer :: operates_on = cell_column
     integer :: gh_shape = gh_quadrature_xyoz
   contains
     procedure, nopass :: code => dummy_code
  end type dummy_type
contains
  subroutine dummy_code()
  end subroutine dummy_code
end module dummy_mod
'''


def test_qr_basis_stub(fortran_writer, fortran_reader):
    ''' Test that basis functions for quadrature are handled correctly for
    kernel stubs.

    '''
    psyir = fortran_reader.psyir_from_source(BASIS)
    metadata = Kernel.create_from_psyir(LFRicKernelMetadata, psyir).metadata
    kernel = LFRicKern()
    kernel.load_meta(metadata)
    generated_code = fortran_writer(kernel.gen_stub)
    assert """\
module dummy_mod
  implicit none
  public

  contains
  subroutine dummy_code(cell, nlayers_field_1, field_1_w0, op_2_ncell_3d, \
op_2, field_3_w2, op_4_ncell_3d, op_4, field_5_wtheta, op_6_ncell_3d, op_6, \
field_7_w2v, op_8_ncell_3d, op_8, field_9_wchi, op_10_ncell_3d, op_10, \
field_11_w2htrace, op_12_ncell_3d, op_12, ndf_w0, undf_w0, map_w0, \
basis_w0_qr_xyoz, ndf_w1, basis_w1_qr_xyoz, ndf_w2, undf_w2, map_w2, \
basis_w2_qr_xyoz, ndf_w3, basis_w3_qr_xyoz, ndf_wtheta, undf_wtheta, \
map_wtheta, basis_wtheta_qr_xyoz, ndf_w2h, basis_w2h_qr_xyoz, ndf_w2v, \
undf_w2v, map_w2v, basis_w2v_qr_xyoz, ndf_w2broken, basis_w2broken_qr_xyoz, \
ndf_wchi, undf_wchi, map_wchi, basis_wchi_qr_xyoz, ndf_w2trace, \
basis_w2trace_qr_xyoz, ndf_w2htrace, undf_w2htrace, map_w2htrace, \
basis_w2htrace_qr_xyoz, ndf_w2vtrace, basis_w2vtrace_qr_xyoz, np_xy_qr_xyoz, \
np_z_qr_xyoz, weights_xy_qr_xyoz, weights_z_qr_xyoz)
    use constants_mod""" in generated_code

    assert """\
    integer(kind=i_def), intent(in) :: cell
    integer(kind=i_def), intent(in) :: ndf_w0
    integer(kind=i_def), intent(in) :: ndf_w1
    integer(kind=i_def), intent(in) :: ndf_w2
    integer(kind=i_def), intent(in) :: ndf_w2broken
    integer(kind=i_def), intent(in) :: ndf_w2h
    integer(kind=i_def), intent(in) :: ndf_w2htrace
    integer(kind=i_def), intent(in) :: ndf_w2trace
    integer(kind=i_def), intent(in) :: ndf_w2v
    integer(kind=i_def), intent(in) :: ndf_w2vtrace
    integer(kind=i_def), intent(in) :: ndf_w3
    integer(kind=i_def), intent(in) :: ndf_wchi
    integer(kind=i_def), intent(in) :: ndf_wtheta
    integer(kind=i_def), intent(in) :: nlayers_field_1
    integer(kind=i_def), intent(in) :: np_xy_qr_xyoz
    integer(kind=i_def), intent(in) :: np_z_qr_xyoz
    integer(kind=i_def), intent(in) :: op_10_ncell_3d
    integer(kind=i_def), intent(in) :: op_12_ncell_3d
    integer(kind=i_def), intent(in) :: op_2_ncell_3d
    integer(kind=i_def), intent(in) :: op_4_ncell_3d
    integer(kind=i_def), intent(in) :: op_6_ncell_3d
    integer(kind=i_def), intent(in) :: op_8_ncell_3d
    integer(kind=i_def), intent(in) :: undf_w0
    integer(kind=i_def), intent(in) :: undf_w2
    integer(kind=i_def), intent(in) :: undf_w2htrace
    integer(kind=i_def), intent(in) :: undf_w2v
    integer(kind=i_def), intent(in) :: undf_wchi
    integer(kind=i_def), intent(in) :: undf_wtheta
    integer(kind=i_def), dimension(ndf_w0), intent(in) :: map_w0
    integer(kind=i_def), dimension(ndf_w2), intent(in) :: map_w2
    integer(kind=i_def), dimension(ndf_w2htrace), intent(in) :: map_w2htrace
    integer(kind=i_def), dimension(ndf_w2v), intent(in) :: map_w2v
    integer(kind=i_def), dimension(ndf_wchi), intent(in) :: map_wchi
    integer(kind=i_def), dimension(ndf_wtheta), intent(in) :: map_wtheta
    real(kind=r_def), dimension(1,ndf_w0,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w0_qr_xyoz
    real(kind=r_def), dimension(1,ndf_w2htrace,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w2htrace_qr_xyoz
    real(kind=r_def), dimension(1,ndf_w2trace,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w2trace_qr_xyoz
    real(kind=r_def), dimension(1,ndf_w2vtrace,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w2vtrace_qr_xyoz
    real(kind=r_def), dimension(1,ndf_w3,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w3_qr_xyoz
    real(kind=r_def), dimension(1,ndf_wchi,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_wchi_qr_xyoz
    real(kind=r_def), dimension(1,ndf_wtheta,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_wtheta_qr_xyoz
    real(kind=r_def), dimension(3,ndf_w1,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w1_qr_xyoz
    real(kind=r_def), dimension(3,ndf_w2,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w2_qr_xyoz
    real(kind=r_def), dimension(3,ndf_w2broken,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w2broken_qr_xyoz
    real(kind=r_def), dimension(3,ndf_w2h,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w2h_qr_xyoz
    real(kind=r_def), dimension(3,ndf_w2v,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w2v_qr_xyoz
    real(kind=r_def), dimension(np_xy_qr_xyoz), intent(in) :: \
weights_xy_qr_xyoz
    real(kind=r_def), dimension(np_z_qr_xyoz), intent(in) :: weights_z_qr_xyoz
    real(kind=r_def), dimension(op_10_ncell_3d,ndf_w2trace,ndf_w2trace), \
intent(inout) :: op_10
    real(kind=r_def), dimension(op_12_ncell_3d,ndf_w2vtrace,ndf_w2vtrace), \
intent(in) :: op_12
    real(kind=r_def), dimension(op_2_ncell_3d,ndf_w1,ndf_w1), intent(inout) \
:: op_2
    real(kind=r_def), dimension(op_4_ncell_3d,ndf_w3,ndf_w3), intent(inout) \
:: op_4
    real(kind=r_def), dimension(op_6_ncell_3d,ndf_w2h,ndf_w2h), intent(inout) \
:: op_6
    real(kind=r_def), dimension(op_8_ncell_3d,ndf_w2broken,ndf_w2broken), \
intent(inout) :: op_8
    real(kind=r_def), dimension(undf_w0), intent(inout) :: field_1_w0
    real(kind=r_def), dimension(undf_w2), intent(in) :: field_3_w2
    real(kind=r_def), dimension(undf_w2htrace), intent(inout) :: \
field_11_w2htrace
    real(kind=r_def), dimension(undf_w2v), intent(in) :: field_7_w2v
    real(kind=r_def), dimension(undf_wchi), intent(in) :: field_9_wchi
    real(kind=r_def), dimension(undf_wtheta), intent(inout) :: field_5_wtheta


  end subroutine dummy_code

end module dummy_mod\n""" in generated_code


def test_stub_basis_wrong_shape(monkeypatch, fortran_reader):
    ''' Check that stub generation for a kernel requiring basis functions
    for quadrature raises the correct errors if the kernel metadata is
    broken '''
    psyir = fortran_reader.psyir_from_source(BASIS)
    metadata = Kernel.create_from_psyir(LFRicKernelMetadata, psyir).metadata
    kernel = LFRicKern()
    kernel.load_meta(metadata)
    monkeypatch.setattr(kernel, "_eval_shapes",
                        value=["gh_quadrature_wrong"])
    with pytest.raises(InternalError) as excinfo:
        _ = kernel.gen_stub
    assert ("Unrecognised evaluator shape: 'gh_quadrature_wrong'"
            in str(excinfo.value))
    monkeypatch.setattr(LFRicConstants, "VALID_QUADRATURE_SHAPES",
                        value=["gh_quadrature_xyz", "gh_quadrature_xyoz",
                               "gh_quadrature_xoyoz", "gh_quadrature_wrong"])
    # Add a fake QR rule for the invalid shape (so that we can get to the bit
    # of code we want to test)
    kernel.qr_rules["gh_quadrature_wrong"] = kernel.QRRule("arg", "arg_name",
                                                           [])
    with pytest.raises(NotImplementedError) as excinfo:
        _ = kernel.gen_stub
    assert ("Unrecognised shape 'gh_quadrature_wrong' specified in "
            "lfric.qr_basis_alloc_args" in str(excinfo.value))


def test_stub_dbasis_wrong_shape(monkeypatch, fortran_reader):
    ''' Check that stub generation for a kernel requiring differential basis
    functions for quadrature raises the correct errors if the kernel metadata
    is broken '''
    # Change metadata to specify differential basis functions
    diff_basis = BASIS.replace("gh_basis", "gh_diff_basis")

    psyir = fortran_reader.psyir_from_source(diff_basis)
    metadata = Kernel.create_from_psyir(LFRicKernelMetadata, psyir).metadata
    kernel = LFRicKern()
    kernel.load_meta(metadata)
    monkeypatch.setattr(kernel, "_eval_shapes",
                        value=["gh_quadrature_wrong"])
    with pytest.raises(InternalError) as excinfo:
        _ = kernel.gen_stub
    assert ("Unrecognised evaluator shape: 'gh_quadrature_wrong'"
            in str(excinfo.value))
    monkeypatch.setattr(LFRicConstants, "VALID_QUADRATURE_SHAPES",
                        value=["gh_quadrature_xyz", "gh_quadrature_xyoz",
                               "gh_quadrature_xoyoz", "gh_quadrature_wrong"])
    # Add a fake QR rule for the invalid shape (so that we can get to the bit
    # of code we want to test)
    kernel.qr_rules["gh_quadrature_wrong"] = kernel.QRRule("arg", "arg_name",
                                                           [])
    with pytest.raises(NotImplementedError) as excinfo:
        _ = kernel.gen_stub
    assert ("Unrecognised shape 'gh_quadrature_wrong' specified in "
            "lfric.qr_basis_alloc_args(). Should be" in str(excinfo.value))
