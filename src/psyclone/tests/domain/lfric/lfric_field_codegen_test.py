# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""
Module containing pytest tests for PSy-layer code generation for the
LFRic field arguments.
"""

import os
import re

import pytest

from psyclone.configuration import Config
from psyclone.domain.lfric import LFRicConstants, LFRicFields, LFRicKern
from psyclone.domain.lfric.kernel import FieldArgMetadata, LFRicKernelMetadata
from psyclone.errors import InternalError
from psyclone.parse.algorithm import parse
from psyclone.psyGen import PSyFactory
from psyclone.tests.lfric_build import LFRicBuild
from psyclone.tests.utilities import get_invoke

# Constants
BASE_PATH = os.path.join(
    os.path.dirname(
        os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    ),
    "test_files",
    "lfric",
)
TEST_API = "lfric"


def test_field(tmpdir):
    """Tests that a call with a set of fields, no basis functions and
    no distributed memory, produces correct code.

    """
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "1_single_invoke.f90"), api=TEST_API
    )
    psy = PSyFactory(TEST_API, distributed_memory=False).create(invoke_info)

    generated_code = psy.gen
    output = (
        "module single_invoke_psy\n"
        "  use constants_mod, only : r_def\n"
        "  use field_mod, only : field_proxy_type, field_type\n"
        "  use testkern_mod, only : testkern_code\n"
        "  implicit none\n"
        "  public\n"
        "\n"
        "  contains\n"
        "  subroutine invoke_0_testkern_type(a, f1, f2, m1, m2)\n"
        "    use constants_mod, only : i_def\n"
        "    integer(kind=i_def) :: cell\n"
        "    integer(kind=i_def) :: loop0_start\n"
        "    integer(kind=i_def) :: loop0_stop\n"
        "    integer(kind=i_def) :: ndf_w1\n"
        "    integer(kind=i_def) :: ndf_w2\n"
        "    integer(kind=i_def) :: ndf_w3\n"
        "    integer(kind=i_def) :: nlayers_f1\n"
        "    integer(kind=i_def) :: undf_w1\n"
        "    integer(kind=i_def) :: undf_w2\n"
        "    integer(kind=i_def) :: undf_w3\n"
        "    integer(kind=i_def), pointer :: map_w1(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w2(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w3(:,:) => null()\n"
        "    real(kind=r_def), intent(in) :: a\n"
        "    real(kind=r_def), pointer, dimension(:) :: f1_data => null()\n"
        "    real(kind=r_def), pointer, dimension(:) :: f2_data => null()\n"
        "    real(kind=r_def), pointer, dimension(:) :: m1_data => null()\n"
        "    real(kind=r_def), pointer, dimension(:) :: m2_data => null()\n"
        "    type(field_proxy_type) :: f1_proxy\n"
        "    type(field_proxy_type) :: f2_proxy\n"
        "    type(field_proxy_type) :: m1_proxy\n"
        "    type(field_proxy_type) :: m2_proxy\n"
        "    type(field_type), intent(in) :: f1\n"
        "    type(field_type), intent(in) :: f2\n"
        "    type(field_type), intent(in) :: m1\n"
        "    type(field_type), intent(in) :: m2\n"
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
        "    ! Set-up all of the loop bounds\n"
        "    loop0_start = 1\n"
        "    loop0_stop = f1_proxy%vspace%get_ncell()\n"
        "\n"
        "    ! Call kernels\n"
        "    do cell = loop0_start, loop0_stop, 1\n"
        "      call testkern_code(nlayers_f1, a, f1_data, f2_data, "
        "m1_data, m2_data, ndf_w1, undf_w1, map_w1(:,cell), "
        "ndf_w2, undf_w2, map_w2(:,cell), ndf_w3, undf_w3, map_w3(:,cell))\n"
        "    enddo\n"
        "\n"
        "  end subroutine invoke_0_testkern_type\n"
        "\n"
        "end module single_invoke_psy\n"
    )
    assert output == str(generated_code)
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_field_deref(tmpdir, dist_mem):
    """Tests that a call with a set of fields (some obtained by
    de-referencing derived types) and no basis functions produces
    correct code.

    """
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "1.13_single_invoke_field_deref.f90"),
        api=TEST_API,
    )
    psy = PSyFactory(TEST_API, distributed_memory=dist_mem).create(invoke_info)
    generated_code = str(psy.gen)
    output = "  subroutine invoke_0_testkern_type(a, f1, est_f2, m1, est_m2)\n"
    assert output in generated_code
    assert "use testkern_mod, only : testkern_code\n" in generated_code
    if dist_mem:
        output = "    use mesh_mod, only : mesh_type\n"
        assert output in generated_code

    assert LFRicBuild(tmpdir).code_compiles(psy)

    assert (
        "    integer(kind=i_def) :: cell\n"
        "    integer(kind=i_def) :: loop0_start\n"
        "    integer(kind=i_def) :: loop0_stop\n"
    ) in generated_code

    assert (
        "    integer(kind=i_def) :: ndf_w1\n"
        "    integer(kind=i_def) :: ndf_w2\n"
        "    integer(kind=i_def) :: ndf_w3\n"
        "    integer(kind=i_def) :: nlayers_f1\n"
        "    integer(kind=i_def) :: undf_w1\n"
        "    integer(kind=i_def) :: undf_w2\n"
        "    integer(kind=i_def) :: undf_w3\n"
        "    integer(kind=i_def), pointer :: map_w1(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w2(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w3(:,:) => null()\n"
        "    real(kind=r_def), intent(in) :: a\n"
        "    real(kind=r_def), pointer, dimension(:) :: est_f2_data => "
        "null()\n"
        "    real(kind=r_def), pointer, dimension(:) :: est_m2_data => "
        "null()\n"
        "    real(kind=r_def), pointer, dimension(:) :: f1_data => null()\n"
        "    real(kind=r_def), pointer, dimension(:) :: m1_data => null()\n"
        "    type(field_proxy_type) :: est_f2_proxy\n"
        "    type(field_proxy_type) :: est_m2_proxy\n"
        "    type(field_proxy_type) :: f1_proxy\n"
        "    type(field_proxy_type) :: m1_proxy\n"
        "    type(field_type), intent(in) :: est_f2\n"
        "    type(field_type), intent(in) :: est_m2\n"
        "    type(field_type), intent(in) :: f1\n"
        "    type(field_type), intent(in) :: m1\n"
    ) in generated_code

    if dist_mem:
        assert "type(mesh_type), pointer :: mesh => null()\n" in generated_code
        assert "integer(kind=i_def) :: max_halo_depth_mesh\n" in generated_code

    output = (
        "\n"
        "    ! Initialise field and/or operator proxies\n"
        "    f1_proxy = f1%get_proxy()\n"
        "    f1_data => f1_proxy%data\n"
        "    est_f2_proxy = est_f2%get_proxy()\n"
        "    est_f2_data => est_f2_proxy%data\n"
        "    m1_proxy = m1%get_proxy()\n"
        "    m1_data => m1_proxy%data\n"
        "    est_m2_proxy = est_m2%get_proxy()\n"
        "    est_m2_data => est_m2_proxy%data\n"
        "\n"
        "    ! Initialise number of layers\n"
        "    nlayers_f1 = f1_proxy%vspace%get_nlayers()\n"
    )
    assert output in generated_code
    if dist_mem:
        output = ("\n    ! Create a mesh object\n"
                  "    mesh => f1_proxy%vspace%get_mesh()\n")
        assert output in generated_code
    output = (
        "\n"
        "    ! Look-up dofmaps for each function space\n"
        "    map_w1 => f1_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2 => est_f2_proxy%vspace%get_whole_dofmap()\n"
        "    map_w3 => est_m2_proxy%vspace%get_whole_dofmap()\n"
        "\n"
    )
    assert output in generated_code
    output = (
        "    ! Initialise number of DoFs for w1\n"
        "    ndf_w1 = f1_proxy%vspace%get_ndf()\n"
        "    undf_w1 = f1_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2\n"
        "    ndf_w2 = est_f2_proxy%vspace%get_ndf()\n"
        "    undf_w2 = est_f2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w3\n"
        "    ndf_w3 = est_m2_proxy%vspace%get_ndf()\n"
        "    undf_w3 = est_m2_proxy%vspace%get_undf()\n"
        "\n"
    )
    assert output in generated_code
    if dist_mem:
        assert "loop0_stop = mesh%get_last_halo_cell(1)\n" in generated_code
        output = (
            "    ! Call kernels and communication routines\n"
            "    if (f1_proxy%is_dirty(depth=1)) then\n"
            "      call f1_proxy%halo_exchange(depth=1)\n"
            "    end if\n"
            "    if (est_f2_proxy%is_dirty(depth=1)) then\n"
            "      call est_f2_proxy%halo_exchange(depth=1)\n"
            "    end if\n"
            "    if (m1_proxy%is_dirty(depth=1)) then\n"
            "      call m1_proxy%halo_exchange(depth=1)\n"
            "    end if\n"
            "    if (est_m2_proxy%is_dirty(depth=1)) then\n"
            "      call est_m2_proxy%halo_exchange(depth=1)\n"
            "    end if\n"
            "    do cell = loop0_start, loop0_stop, 1\n"
        )
        assert output in generated_code
    else:
        assert "loop0_stop = f1_proxy%vspace%get_ncell()\n" in generated_code
        output = (
            "    ! Call kernels\n    do cell = loop0_start, loop0_stop, 1\n"
        )
        assert output in generated_code
    output = (
        "      call testkern_code(nlayers_f1, a, f1_data, est_f2_data, "
        "m1_data, est_m2_data, ndf_w1, undf_w1, map_w1(:,cell), ndf_w2, "
        "undf_w2, map_w2(:,cell), ndf_w3, undf_w3, map_w3(:,cell))\n"
        "    enddo\n"
    )
    assert output in generated_code
    if dist_mem:
        output = (
            "\n"
            "    ! Set halos dirty/clean for fields modified in the "
            "above loop(s)\n"
            "    call f1_proxy%set_dirty()\n"
        )
        assert output in generated_code


def test_field_fs(tmpdir):
    """Tests that a call with a set of fields making use of all
    function spaces and no basis functions produces correct code.

    """
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "1.5_single_invoke_fs.f90"), api=TEST_API
    )
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)

    assert LFRicBuild(tmpdir).code_compiles(psy)

    generated_code = str(psy.gen)
    output = """\
module single_invoke_fs_psy
  use field_mod, only : field_proxy_type, field_type
  use testkern_fs_mod, only : testkern_fs_code
  use constants_mod, only : r_def
  implicit none
  public

  contains
  subroutine invoke_0_testkern_fs_type(f1, f2, m1, m2, f3, f4, m3, m4, f5, \
f6, m5, m6, m7)
    use mesh_mod, only : mesh_type
    use constants_mod, only : i_def
    integer(kind=i_def) :: cell
    integer(kind=i_def) :: loop0_start
    integer(kind=i_def) :: loop0_stop
    integer(kind=i_def) :: max_halo_depth_mesh
    integer(kind=i_def) :: ndf_any_w2
    integer(kind=i_def) :: ndf_w0
    integer(kind=i_def) :: ndf_w1
    integer(kind=i_def) :: ndf_w2
    integer(kind=i_def) :: ndf_w2broken
    integer(kind=i_def) :: ndf_w2h
    integer(kind=i_def) :: ndf_w2htrace
    integer(kind=i_def) :: ndf_w2trace
    integer(kind=i_def) :: ndf_w2v
    integer(kind=i_def) :: ndf_w2vtrace
    integer(kind=i_def) :: ndf_w3
    integer(kind=i_def) :: ndf_wchi
    integer(kind=i_def) :: ndf_wtheta
    integer(kind=i_def) :: nlayers_f1
    integer(kind=i_def) :: undf_any_w2
    integer(kind=i_def) :: undf_w0
    integer(kind=i_def) :: undf_w1
    integer(kind=i_def) :: undf_w2
    integer(kind=i_def) :: undf_w2broken
    integer(kind=i_def) :: undf_w2h
    integer(kind=i_def) :: undf_w2htrace
    integer(kind=i_def) :: undf_w2trace
    integer(kind=i_def) :: undf_w2v
    integer(kind=i_def) :: undf_w2vtrace
    integer(kind=i_def) :: undf_w3
    integer(kind=i_def) :: undf_wchi
    integer(kind=i_def) :: undf_wtheta
    integer(kind=i_def), pointer :: map_any_w2(:,:) => null()
    integer(kind=i_def), pointer :: map_w0(:,:) => null()
    integer(kind=i_def), pointer :: map_w1(:,:) => null()
    integer(kind=i_def), pointer :: map_w2(:,:) => null()
    integer(kind=i_def), pointer :: map_w2broken(:,:) => null()
    integer(kind=i_def), pointer :: map_w2h(:,:) => null()
    integer(kind=i_def), pointer :: map_w2htrace(:,:) => null()
    integer(kind=i_def), pointer :: map_w2trace(:,:) => null()
    integer(kind=i_def), pointer :: map_w2v(:,:) => null()
    integer(kind=i_def), pointer :: map_w2vtrace(:,:) => null()
    integer(kind=i_def), pointer :: map_w3(:,:) => null()
    integer(kind=i_def), pointer :: map_wchi(:,:) => null()
    integer(kind=i_def), pointer :: map_wtheta(:,:) => null()
    real(kind=r_def), pointer, dimension(:) :: f1_data => null()
    real(kind=r_def), pointer, dimension(:) :: f2_data => null()
    real(kind=r_def), pointer, dimension(:) :: f3_data => null()
    real(kind=r_def), pointer, dimension(:) :: f4_data => null()
    real(kind=r_def), pointer, dimension(:) :: f5_data => null()
    real(kind=r_def), pointer, dimension(:) :: f6_data => null()
    real(kind=r_def), pointer, dimension(:) :: m1_data => null()
    real(kind=r_def), pointer, dimension(:) :: m2_data => null()
    real(kind=r_def), pointer, dimension(:) :: m3_data => null()
    real(kind=r_def), pointer, dimension(:) :: m4_data => null()
    real(kind=r_def), pointer, dimension(:) :: m5_data => null()
    real(kind=r_def), pointer, dimension(:) :: m6_data => null()
    real(kind=r_def), pointer, dimension(:) :: m7_data => null()
    type(field_proxy_type) :: f1_proxy
    type(field_proxy_type) :: f2_proxy
    type(field_proxy_type) :: f3_proxy
    type(field_proxy_type) :: f4_proxy
    type(field_proxy_type) :: f5_proxy
    type(field_proxy_type) :: f6_proxy
    type(field_proxy_type) :: m1_proxy
    type(field_proxy_type) :: m2_proxy
    type(field_proxy_type) :: m3_proxy
    type(field_proxy_type) :: m4_proxy
    type(field_proxy_type) :: m5_proxy
    type(field_proxy_type) :: m6_proxy
    type(field_proxy_type) :: m7_proxy
    type(field_type), intent(in) :: f1
    type(field_type), intent(in) :: f2
    type(field_type), intent(in) :: f3
    type(field_type), intent(in) :: f4
    type(field_type), intent(in) :: f5
    type(field_type), intent(in) :: f6
    type(field_type), intent(in) :: m1
    type(field_type), intent(in) :: m2
    type(field_type), intent(in) :: m3
    type(field_type), intent(in) :: m4
    type(field_type), intent(in) :: m5
    type(field_type), intent(in) :: m6
    type(field_type), intent(in) :: m7
    type(mesh_type), pointer :: mesh => null()
"""
    assert output in generated_code
    output = (
        "    ! Initialise field and/or operator proxies\n"
        "    f1_proxy = f1%get_proxy()\n"
        "    f1_data => f1_proxy%data\n"
        "    f2_proxy = f2%get_proxy()\n"
        "    f2_data => f2_proxy%data\n"
        "    m1_proxy = m1%get_proxy()\n"
        "    m1_data => m1_proxy%data\n"
        "    m2_proxy = m2%get_proxy()\n"
        "    m2_data => m2_proxy%data\n"
        "    f3_proxy = f3%get_proxy()\n"
        "    f3_data => f3_proxy%data\n"
        "    f4_proxy = f4%get_proxy()\n"
        "    f4_data => f4_proxy%data\n"
        "    m3_proxy = m3%get_proxy()\n"
        "    m3_data => m3_proxy%data\n"
        "    m4_proxy = m4%get_proxy()\n"
        "    m4_data => m4_proxy%data\n"
        "    f5_proxy = f5%get_proxy()\n"
        "    f5_data => f5_proxy%data\n"
        "    f6_proxy = f6%get_proxy()\n"
        "    f6_data => f6_proxy%data\n"
        "    m5_proxy = m5%get_proxy()\n"
        "    m5_data => m5_proxy%data\n"
        "    m6_proxy = m6%get_proxy()\n"
        "    m6_data => m6_proxy%data\n"
        "    m7_proxy = m7%get_proxy()\n"
        "    m7_data => m7_proxy%data\n"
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
        "    map_w0 => m1_proxy%vspace%get_whole_dofmap()\n"
        "    map_w3 => m2_proxy%vspace%get_whole_dofmap()\n"
        "    map_wtheta => f3_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2h => f4_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2v => m3_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2broken => m4_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2trace => f5_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2htrace => f6_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2vtrace => m5_proxy%vspace%get_whole_dofmap()\n"
        "    map_wchi => m6_proxy%vspace%get_whole_dofmap()\n"
        "    map_any_w2 => m7_proxy%vspace%get_whole_dofmap()\n"
        "\n"
        "    ! Initialise number of DoFs for w1\n"
        "    ndf_w1 = f1_proxy%vspace%get_ndf()\n"
        "    undf_w1 = f1_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2\n"
        "    ndf_w2 = f2_proxy%vspace%get_ndf()\n"
        "    undf_w2 = f2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w0\n"
        "    ndf_w0 = m1_proxy%vspace%get_ndf()\n"
        "    undf_w0 = m1_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w3\n"
        "    ndf_w3 = m2_proxy%vspace%get_ndf()\n"
        "    undf_w3 = m2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for wtheta\n"
        "    ndf_wtheta = f3_proxy%vspace%get_ndf()\n"
        "    undf_wtheta = f3_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2h\n"
        "    ndf_w2h = f4_proxy%vspace%get_ndf()\n"
        "    undf_w2h = f4_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2v\n"
        "    ndf_w2v = m3_proxy%vspace%get_ndf()\n"
        "    undf_w2v = m3_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2broken\n"
        "    ndf_w2broken = m4_proxy%vspace%get_ndf()\n"
        "    undf_w2broken = m4_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2trace\n"
        "    ndf_w2trace = f5_proxy%vspace%get_ndf()\n"
        "    undf_w2trace = f5_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2htrace\n"
        "    ndf_w2htrace = f6_proxy%vspace%get_ndf()\n"
        "    undf_w2htrace = f6_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2vtrace\n"
        "    ndf_w2vtrace = m5_proxy%vspace%get_ndf()\n"
        "    undf_w2vtrace = m5_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for wchi\n"
        "    ndf_wchi = m6_proxy%vspace%get_ndf()\n"
        "    undf_wchi = m6_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for any_w2\n"
        "    ndf_any_w2 = m7_proxy%vspace%get_ndf()\n"
        "    undf_any_w2 = m7_proxy%vspace%get_undf()\n"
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
        "    if (f4_proxy%is_dirty(depth=1)) then\n"
        "      call f4_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m3_proxy%is_dirty(depth=1)) then\n"
        "      call m3_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m4_proxy%is_dirty(depth=1)) then\n"
        "      call m4_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (f5_proxy%is_dirty(depth=1)) then\n"
        "      call f5_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (f6_proxy%is_dirty(depth=1)) then\n"
        "      call f6_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m5_proxy%is_dirty(depth=1)) then\n"
        "      call m5_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m6_proxy%is_dirty(depth=1)) then\n"
        "      call m6_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m7_proxy%is_dirty(depth=1)) then\n"
        "      call m7_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    do cell = loop0_start, loop0_stop, 1\n"
        "      call testkern_fs_code(nlayers_f1, f1_data, f2_data, "
        "m1_data, m2_data, f3_data, f4_data, "
        "m3_data, m4_data, f5_data, f6_data, "
        "m5_data, m6_data, m7_data, ndf_w1, undf_w1, "
        "map_w1(:,cell), ndf_w2, undf_w2, map_w2(:,cell), ndf_w0, undf_w0, "
        "map_w0(:,cell), ndf_w3, undf_w3, map_w3(:,cell), ndf_wtheta, "
        "undf_wtheta, map_wtheta(:,cell), ndf_w2h, undf_w2h, "
        "map_w2h(:,cell), ndf_w2v, undf_w2v, map_w2v(:,cell), ndf_w2broken, "
        "undf_w2broken, map_w2broken(:,cell), ndf_w2trace, undf_w2trace, "
        "map_w2trace(:,cell), ndf_w2htrace, undf_w2htrace, "
        "map_w2htrace(:,cell), ndf_w2vtrace, undf_w2vtrace, "
        "map_w2vtrace(:,cell), ndf_wchi, undf_wchi, map_wchi(:,cell), "
        "ndf_any_w2, undf_any_w2, map_any_w2(:,cell))\n"
        "    enddo\n"
        "\n"
        "    ! Set halos dirty/clean for fields modified in the above loop(s)"
        "\n"
        "    call f1_proxy%set_dirty()\n"
        "    call f3_proxy%set_dirty()\n"
        "    call f3_proxy%set_clean(1)\n"
        "\n"
        "  end subroutine invoke_0_testkern_fs_type\n"
        "\n"
        "end module single_invoke_fs_psy"
    )
    assert output in generated_code


def test_vector_field(tmpdir):
    """Tests that a vector field is declared correctly in the PSy
    layer."""
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "8_vector_field.f90"), api=TEST_API
    )
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)
    generated_code = str(psy.gen)

    assert LFRicBuild(tmpdir).code_compiles(psy)

    assert (
        "subroutine invoke_0_testkern_coord_w0_type(f1, chi, f2)"
        in generated_code
    )
    assert "type(field_type), intent(in) :: f1" in generated_code
    assert (
        "type(field_type), dimension(3), intent(in) :: chi" in generated_code
    )
    assert "type(field_type), intent(in) :: f2" in generated_code


def test_vector_field_2(tmpdir):
    """Tests that a vector field is indexed correctly in the PSy layer."""
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "8_vector_field_2.f90"), api=TEST_API
    )
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)
    generated_code = str(psy.gen)

    assert LFRicBuild(tmpdir).code_compiles(psy)

    # All references to chi_proxy should be chi_proxy(1)
    assert "chi_proxy%" not in generated_code
    assert generated_code.count("chi_proxy(1)%vspace") == 5
    # Use each chi field individually in the kernel
    assert "chi_1_data, chi_2_data, chi_3_data" in generated_code


def test_mkern_invoke_vec_fields():
    """Test that correct code is produced when there are multiple
    kernels within an invoke with vector fields"""
    _, invoke_info = parse(
        os.path.join(BASE_PATH, "4.2_multikernel_invokes.f90"), api=TEST_API
    )
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)
    generated_code = str(psy.gen)
    # 1st test for duplication of name vector-field declaration
    assert (
        "type(field_type), intent(in) :: f1, chi(3), chi(3)"
        not in generated_code
    )
    # 2nd test for duplication of name vector-field declaration
    assert (
        "type(field_proxy_type) f1_proxy, chi_proxy(3), chi_proxy(3)"
        not in generated_code
    )


# Tests for Invokes calling kernels that contain integer-valued fields


def test_int_field_fs(tmp_path):
    """Tests that a call with a set of integer-valued fields making use of
    all function spaces and no basis functions produces correct code."""
    _, invoke_info = parse(
        os.path.join(
            BASE_PATH, "1.5.5_single_invoke_write_multi_fs_int_field.f90"
        ),
        api=TEST_API,
    )
    psy = PSyFactory(TEST_API, distributed_memory=True).create(invoke_info)

    generated_code = str(psy.gen)

    # Shorten the test by generating some of the expected output.
    fld_names = ["f1", "f2", "f3", "f4", "f5", "f6", "f7", "f8", "m1", "m2",
                 "m3", "m4", "m5", "m6", "m7"]
    declarations = []
    data_ptrs = []
    proxies = []
    for fld in fld_names:
        declarations.append(
            f"    type(integer_field_type), intent(in) :: {fld}")
        data_ptrs.append(
            f"    integer(kind=i_def), pointer, dimension(:) :: {fld}_data "
            f"=> null()")
        proxies.append(f"    type(integer_field_proxy_type) :: {fld}_proxy")
    decln_text = "\n".join(declarations)
    ptrs_text = "\n".join(data_ptrs)
    proxies_text = "\n".join(proxies)

    ndfs = []
    undfs = []
    maps = []
    for space in ["ads1_m7__1", "any_w2", "as1_f8__1", "w0", "w1", "w2",
                  "w2broken", "w2h", "w2htrace", "w2trace",
                  "w2v", "w2vtrace", "w3", "wchi", "wtheta"]:
        ndfs.append(f"    integer(kind=i_def) :: ndf_{space}")
        undfs.append(f"    integer(kind=i_def) :: undf_{space}")
        maps.append(f"    integer(kind=i_def), pointer :: map_{space}(:,:) "
                    f"=> null()")
    ndf_text = "\n".join(ndfs)
    undf_text = "\n".join(undfs)
    maps_text = "\n".join(maps)

    expected = f"""module single_invoke_fs_int_field_psy
  use integer_field_mod, only : integer_field_proxy_type, integer_field_type
  use testkern_fs_int_field_mod, only : testkern_fs_int_field_code
  use constants_mod, only : i_def
  implicit none
  public

  contains
  subroutine invoke_0_testkern_fs_int_field_type(f1, f2, m1, m2, f3, f4, m3, \
m4, f5, f6, m5, m6, f7, f8, m7)
    use mesh_mod, only : mesh_type
    integer(kind=i_def) :: cell
    integer(kind=i_def) :: loop0_start
    integer(kind=i_def) :: loop0_stop
    integer(kind=i_def) :: max_halo_depth_mesh
{ndf_text}
    integer(kind=i_def) :: nlayers_f1
{undf_text}
{maps_text}
{ptrs_text}
{proxies_text}
{decln_text}
    type(mesh_type), pointer :: mesh => null()
"""
    assert expected in generated_code
    output = (
        "    ! Initialise field and/or operator proxies\n"
        "    f1_proxy = f1%get_proxy()\n"
        "    f1_data => f1_proxy%data\n"
        "    f2_proxy = f2%get_proxy()\n"
        "    f2_data => f2_proxy%data\n"
        "    m1_proxy = m1%get_proxy()\n"
        "    m1_data => m1_proxy%data\n"
        "    m2_proxy = m2%get_proxy()\n"
        "    m2_data => m2_proxy%data\n"
        "    f3_proxy = f3%get_proxy()\n"
        "    f3_data => f3_proxy%data\n"
        "    f4_proxy = f4%get_proxy()\n"
        "    f4_data => f4_proxy%data\n"
        "    m3_proxy = m3%get_proxy()\n"
        "    m3_data => m3_proxy%data\n"
        "    m4_proxy = m4%get_proxy()\n"
        "    m4_data => m4_proxy%data\n"
        "    f5_proxy = f5%get_proxy()\n"
        "    f5_data => f5_proxy%data\n"
        "    f6_proxy = f6%get_proxy()\n"
        "    f6_data => f6_proxy%data\n"
        "    m5_proxy = m5%get_proxy()\n"
        "    m5_data => m5_proxy%data\n"
        "    m6_proxy = m6%get_proxy()\n"
        "    m6_data => m6_proxy%data\n"
        "    f7_proxy = f7%get_proxy()\n"
        "    f7_data => f7_proxy%data\n"
        "    f8_proxy = f8%get_proxy()\n"
        "    f8_data => f8_proxy%data\n"
        "    m7_proxy = m7%get_proxy()\n"
        "    m7_data => m7_proxy%data\n"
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
        "    map_w0 => m1_proxy%vspace%get_whole_dofmap()\n"
        "    map_w3 => m2_proxy%vspace%get_whole_dofmap()\n"
        "    map_wtheta => f3_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2h => f4_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2v => m3_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2broken => m4_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2trace => f5_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2htrace => f6_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2vtrace => m5_proxy%vspace%get_whole_dofmap()\n"
        "    map_wchi => m6_proxy%vspace%get_whole_dofmap()\n"
        "    map_any_w2 => f7_proxy%vspace%get_whole_dofmap()\n"
        "    map_as1_f8__1 => f8_proxy%vspace%get_whole_dofmap()\n"
        "    map_ads1_m7__1 => m7_proxy%vspace%get_whole_dofmap()\n"
        "\n"
        "    ! Initialise number of DoFs for w1\n"
        "    ndf_w1 = f1_proxy%vspace%get_ndf()\n"
        "    undf_w1 = f1_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2\n"
        "    ndf_w2 = f2_proxy%vspace%get_ndf()\n"
        "    undf_w2 = f2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w0\n"
        "    ndf_w0 = m1_proxy%vspace%get_ndf()\n"
        "    undf_w0 = m1_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w3\n"
        "    ndf_w3 = m2_proxy%vspace%get_ndf()\n"
        "    undf_w3 = m2_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for wtheta\n"
        "    ndf_wtheta = f3_proxy%vspace%get_ndf()\n"
        "    undf_wtheta = f3_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2h\n"
        "    ndf_w2h = f4_proxy%vspace%get_ndf()\n"
        "    undf_w2h = f4_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2v\n"
        "    ndf_w2v = m3_proxy%vspace%get_ndf()\n"
        "    undf_w2v = m3_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2broken\n"
        "    ndf_w2broken = m4_proxy%vspace%get_ndf()\n"
        "    undf_w2broken = m4_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2trace\n"
        "    ndf_w2trace = f5_proxy%vspace%get_ndf()\n"
        "    undf_w2trace = f5_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2htrace\n"
        "    ndf_w2htrace = f6_proxy%vspace%get_ndf()\n"
        "    undf_w2htrace = f6_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for w2vtrace\n"
        "    ndf_w2vtrace = m5_proxy%vspace%get_ndf()\n"
        "    undf_w2vtrace = m5_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for wchi\n"
        "    ndf_wchi = m6_proxy%vspace%get_ndf()\n"
        "    undf_wchi = m6_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for any_w2\n"
        "    ndf_any_w2 = f7_proxy%vspace%get_ndf()\n"
        "    undf_any_w2 = f7_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for as1:f8\n"
        "    ndf_as1_f8__1 = f8_proxy%vspace%get_ndf()\n"
        "    undf_as1_f8__1 = f8_proxy%vspace%get_undf()\n"
        "\n"
        "    ! Initialise number of DoFs for ads1:m7\n"
        "    ndf_ads1_m7__1 = m7_proxy%vspace%get_ndf()\n"
        "    undf_ads1_m7__1 = m7_proxy%vspace%get_undf()\n"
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
        "    if (f4_proxy%is_dirty(depth=1)) then\n"
        "      call f4_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m3_proxy%is_dirty(depth=1)) then\n"
        "      call m3_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m4_proxy%is_dirty(depth=1)) then\n"
        "      call m4_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (f5_proxy%is_dirty(depth=1)) then\n"
        "      call f5_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (f6_proxy%is_dirty(depth=1)) then\n"
        "      call f6_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m5_proxy%is_dirty(depth=1)) then\n"
        "      call m5_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m6_proxy%is_dirty(depth=1)) then\n"
        "      call m6_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (f7_proxy%is_dirty(depth=1)) then\n"
        "      call f7_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (f8_proxy%is_dirty(depth=1)) then\n"
        "      call f8_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    if (m7_proxy%is_dirty(depth=1)) then\n"
        "      call m7_proxy%halo_exchange(depth=1)\n"
        "    end if\n"
        "    do cell = loop0_start, loop0_stop, 1\n"
        "      call testkern_fs_int_field_code(nlayers_f1, f1_data, "
        "f2_data, m1_data, m2_data, f3_data, "
        "f4_data, m3_data, m4_data, f5_data, "
        "f6_data, m5_data, m6_data, f7_data, "
        "f8_data, m7_data, ndf_w1, undf_w1, map_w1(:,cell), "
        "ndf_w2, undf_w2, map_w2(:,cell), ndf_w0, undf_w0, map_w0(:,cell), "
        "ndf_w3, undf_w3, map_w3(:,cell), ndf_wtheta, undf_wtheta, "
        "map_wtheta(:,cell), ndf_w2h, undf_w2h, map_w2h(:,cell), ndf_w2v, "
        "undf_w2v, map_w2v(:,cell), ndf_w2broken, undf_w2broken, "
        "map_w2broken(:,cell), ndf_w2trace, undf_w2trace, "
        "map_w2trace(:,cell), ndf_w2htrace, undf_w2htrace, "
        "map_w2htrace(:,cell), ndf_w2vtrace, undf_w2vtrace, "
        "map_w2vtrace(:,cell), ndf_wchi, undf_wchi, map_wchi(:,cell), "
        "ndf_any_w2, undf_any_w2, map_any_w2(:,cell), ndf_as1_f8__1, "
        "undf_as1_f8__1, map_as1_f8__1(:,cell), ndf_ads1_m7__1, "
        "undf_ads1_m7__1, map_ads1_m7__1(:,cell))\n"
        "    enddo\n"
        "\n"
        "    ! Set halos dirty/clean for fields modified in the above "
        "loop(s)\n"
        "    call f2_proxy%set_dirty()\n"
        "    call f3_proxy%set_dirty()\n"
        "    call f3_proxy%set_clean(1)\n"
        "    call f8_proxy%set_dirty()\n"
        "    call m7_proxy%set_dirty()\n"
        "    call m7_proxy%set_clean(1)\n"
        "\n"
        "  end subroutine invoke_0_testkern_fs_int_field_type\n"
        "\n"
        "end module single_invoke_fs_int_field_psy\n"
    )
    for line in output.split("\n"):
        if line:
            assert line in generated_code, line
    assert LFRicBuild(tmp_path).code_compiles(psy)


def test_int_field_2qr_shapes(dist_mem, tmpdir):
    """Check that we can generate correct call for a kernel that requires
    two types of quadrature (here XYoZ and face) for integer fields
    Note: Basis and differential basis functions for all fields (real and
    integer) are real-valued.

    """
    _, invoke_info = parse(
        os.path.join(
            BASE_PATH, "1.1.9_single_invoke_2qr_shapes_int_field.f90"
        ),
        api=TEST_API,
    )
    psy = PSyFactory(TEST_API, distributed_memory=dist_mem).create(invoke_info)
    code = str(psy.gen)
    # Check that the qr-related variables are all declared
    assert "type(quadrature_xyoz_type), intent(in) :: qr_xyoz\n" in code
    assert "type(quadrature_face_type), intent(in) :: qr_face\n" in code

    expected = """
    real(kind=r_def), allocatable :: basis_w2_qr_xyoz(:,:,:,:)
    real(kind=r_def), allocatable :: basis_w2_qr_face(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_wchi_qr_xyoz(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_wchi_qr_face(:,:,:,:)
    real(kind=r_def), allocatable :: basis_ads1_f3__1_qr_xyoz(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_ads1_f3__1_qr_xyoz(:,:,:,:)
    real(kind=r_def), allocatable :: basis_ads1_f3__1_qr_face(:,:,:,:)
    real(kind=r_def), allocatable :: diff_basis_ads1_f3__1_qr_face(:,:,:,:)
"""
    for line in expected.split("\n"):
        assert line in code, line
    assert (
        "    real(kind=r_def), pointer, dimension(:,:) :: "
        "weights_xyz_qr_face => null()\n" in code
    )
    assert "    integer(kind=i_def) :: np_xyz_qr_face\n" in code
    assert "    integer(kind=i_def) :: nfaces_qr_face\n" in code
    assert (
        "    integer(kind=i_def) :: np_xy_qr_xyoz\n"
        "    integer(kind=i_def) :: np_xyz_qr_face\n"
        "    integer(kind=i_def) :: np_z_qr_xyoz\n" in code)
    assert (
        "    real(kind=r_def), pointer :: weights_xy_qr_xyoz(:) => "
        "null()\n"
        "    real(kind=r_def), pointer :: weights_z_qr_xyoz(:) => "
        "null()\n"
        "    real(kind=r_def), pointer, dimension(:,:) :: weights_xyz_qr_face "
        "=> null()\n" in code
    )
    assert "type(quadrature_face_proxy_type) :: qr_face_proxy\n" in code
    assert "type(quadrature_xyoz_proxy_type) :: qr_xyoz_proxy\n" in code
    # Allocation and computation of (some of) the basis/differential
    # basis functions
    assert ("    ALLOCATE(basis_ads1_f3__1_qr_xyoz(dim_ads1,"
            "ndf_ads1_f3__1,np_xy_qr_xyoz,np_z_qr_xyoz))\n"
            "    ALLOCATE(diff_basis_ads1_f3__1_qr_xyoz(diff_dim_ads1,"
            "ndf_ads1_f3__1,np_xy_qr_xyoz,np_z_qr_xyoz))\n"
            "    ALLOCATE(basis_ads1_f3__1_qr_face(dim_ads1,"
            "ndf_ads1_f3__1,np_xyz_qr_face,nfaces_qr_face))\n"
            "    ALLOCATE(diff_basis_ads1_f3__1_qr_face(diff_dim_ads1,"
            "ndf_ads1_f3__1,np_xyz_qr_face,nfaces_qr_face))\n"
            in code)
    assert ("    call qr_xyoz%compute_function(BASIS, f3_proxy%vspace, "
            "dim_ads1, ndf_ads1_f3__1, basis_ads1_f3__1_qr_xyoz)\n"
            "    call qr_xyoz%compute_function(DIFF_BASIS, "
            "f3_proxy%vspace, diff_dim_ads1, ndf_ads1_f3__1, "
            "diff_basis_ads1_f3__1_qr_xyoz)\n"
            "    call qr_face%compute_function(BASIS, f3_proxy%vspace, "
            "dim_ads1, ndf_ads1_f3__1, basis_ads1_f3__1_qr_face)\n"
            "    call qr_face%compute_function(DIFF_BASIS, "
            "f3_proxy%vspace, diff_dim_ads1, ndf_ads1_f3__1, "
            "diff_basis_ads1_f3__1_qr_face)\n" in code)
    # Check that the kernel call itself is correct
    assert (
        "testkern_2qr_int_field_code(nlayers_f1, f1_data, "
        "f2_1_data, f2_2_data, f2_3_data, f3_data, "
        "istp, ndf_w2, undf_w2, map_w2(:,cell), basis_w2_qr_xyoz, "
        "basis_w2_qr_face, ndf_wchi, undf_wchi, map_wchi(:,cell), "
        "diff_basis_wchi_qr_xyoz, diff_basis_wchi_qr_face, ndf_ads1_f3__1, "
        "undf_ads1_f3__1, map_ads1_f3__1(:,cell), basis_ads1_f3__1_qr_xyoz, "
        "basis_ads1_f3__1_qr_face, diff_basis_ads1_f3__1_qr_xyoz, "
        "diff_basis_ads1_f3__1_qr_face, np_xy_qr_xyoz, np_z_qr_xyoz, "
        "weights_xy_qr_xyoz, weights_z_qr_xyoz, nfaces_qr_face, "
        "np_xyz_qr_face, weights_xyz_qr_face)\n" in code
    )
    assert LFRicBuild(tmpdir).code_compiles(psy)


# Tests for Invokes calling kernels that contain real- and
# integer-valued fields


def test_int_real_field_fs(dist_mem, tmpdir):
    """Tests that an invoke calling a kernel with integer-valued
    fields and a kernel with real-valued fields on all function
    spaces produces correct code.

    """
    psy, _ = get_invoke(
        "4.14_multikernel_invokes_real_int_field_fs.f90",
        api=TEST_API,
        dist_mem=dist_mem,
        idx=0,
    )
    generated_code = str(psy.gen)

    output = (
        "module multikernel_invokes_real_int_field_fs_psy\n"
        "  use integer_field_mod, only : integer_field_proxy_type, "
        "integer_field_type\n"
        "  use testkern_fs_int_field_mod, only : testkern_fs_int_field_code\n"
        "  use field_mod, only : field_proxy_type, field_type\n"
        "  use testkern_fs_mod, only : testkern_fs_code\n"
        "  use constants_mod, only : i_def, r_def\n"
        "  implicit none\n"
        "  public\n\n"
        "  contains\n"
        "  subroutine invoke_integer_and_real_field(i1, i2, n1, n2, i3, "
        "i4, n3, n4, i5, i6, n5, n6, i7, i8, n7, f1, f2, m1, m2, f3, f4, "
        "m3, m4, f5, f6, m5, m6, m7)\n"
    )
    assert output in generated_code

    # Integer field declarations.
    ifield_decls = []
    idata_decls = []
    for fname in ["i1", "i2", "i3", "i4", "i5", "i6", "i7", "i8",
                  "n1", "n2", "n3", "n4", "n5", "n6", "n7"]:
        ifield_decls.append(
            f"    type(integer_field_type), intent(in) :: {fname}")
        idata_decls.append(
            f"    integer(kind=i_def), pointer, dimension(:) :: "
            f"{fname}_data => null()")

    assert "\n".join(ifield_decls) in generated_code
    assert "\n".join(idata_decls) in generated_code

    # Real field declarations.
    rfield_decls = []
    rdata_decls = []
    for fname in ["f1", "f2", "f3", "f4", "f5", "f6", "m1", "m2",
                  "m3", "m4", "m5", "m6", "m7"]:
        rfield_decls.append(
            f"    type(field_type), intent(in) :: {fname}")
        rdata_decls.append(
            f"    real(kind=r_def), pointer, dimension(:) :: {fname}_data "
            f"=> null()")
    assert "\n".join(rfield_decls) in generated_code
    assert "\n".join(rdata_decls) in generated_code

    # Number of layers and the mesh are determined from the first integer
    # field. Maps for function spaces are determined from the first kernel
    # call with integer fields
    output = (
        "    ! Initialise number of layers\n"
        "    nlayers_f1 = f1_proxy%vspace%get_nlayers()\n"
        "    nlayers_i1 = i1_proxy%vspace%get_nlayers()\n"
        "\n"
    )
    if dist_mem:
        output += (
            "    ! Create a mesh object\n"
            "    mesh => i1_proxy%vspace%get_mesh()\n"
            "    max_halo_depth_mesh = mesh%get_halo_depth()\n"
            "\n"
        )
    output += (
        "    ! Look-up dofmaps for each function space\n"
        "    map_w1 => i1_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2 => i2_proxy%vspace%get_whole_dofmap()\n"
        "    map_w0 => n1_proxy%vspace%get_whole_dofmap()\n"
        "    map_w3 => n2_proxy%vspace%get_whole_dofmap()\n"
        "    map_wtheta => i3_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2h => i4_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2v => n3_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2broken => n4_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2trace => i5_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2htrace => i6_proxy%vspace%get_whole_dofmap()\n"
        "    map_w2vtrace => n5_proxy%vspace%get_whole_dofmap()\n"
        "    map_wchi => n6_proxy%vspace%get_whole_dofmap()\n"
        "    map_any_w2 => i7_proxy%vspace%get_whole_dofmap()\n"
        "    map_as1_i8__1 => i8_proxy%vspace%get_whole_dofmap()\n"
        "    map_ads1_n7__1 => n7_proxy%vspace%get_whole_dofmap()\n"
    )
    assert output in generated_code
    # Kernel calls are the same regardless of distributed memory
    kern1_call = (
        "     call testkern_fs_int_field_code(nlayers_i1, i1_data, "
        "i2_data, n1_data, n2_data, i3_data, "
        "i4_data, n3_data, n4_data, i5_data, "
        "i6_data, n5_data, n6_data, i7_data, "
        "i8_data, n7_data, ndf_w1, undf_w1, map_w1(:,cell), "
        "ndf_w2, undf_w2, map_w2(:,cell), ndf_w0, undf_w0, "
        "map_w0(:,cell), ndf_w3, undf_w3, map_w3(:,cell), ndf_wtheta, "
        "undf_wtheta, map_wtheta(:,cell), ndf_w2h, undf_w2h, "
        "map_w2h(:,cell), ndf_w2v, undf_w2v, map_w2v(:,cell), "
        "ndf_w2broken, undf_w2broken, map_w2broken(:,cell), ndf_w2trace, "
        "undf_w2trace, map_w2trace(:,cell), ndf_w2htrace, undf_w2htrace, "
        "map_w2htrace(:,cell), ndf_w2vtrace, undf_w2vtrace, "
        "map_w2vtrace(:,cell), ndf_wchi, undf_wchi, map_wchi(:,cell), "
        "ndf_any_w2, undf_any_w2, map_any_w2(:,cell), ndf_as1_i8__1, "
        "undf_as1_i8__1, map_as1_i8__1(:,cell), ndf_ads1_n7__1, "
        "undf_ads1_n7__1, map_ads1_n7__1(:,cell))\n")
    assert kern1_call in generated_code
    kern2_call = (
        "      call testkern_fs_code(nlayers_f1, f1_data, f2_data, "
        "m1_data, m2_data, f3_data, f4_data, "
        "m3_data, m4_data, f5_data, f6_data, "
        "m5_data, m6_data, m7_data, ndf_w1, undf_w1, "
        "map_w1(:,cell), ndf_w2, undf_w2, map_w2(:,cell), ndf_w0, undf_w0, "
        "map_w0(:,cell), ndf_w3, undf_w3, map_w3(:,cell), ndf_wtheta, "
        "undf_wtheta, map_wtheta(:,cell), ndf_w2h, undf_w2h, map_w2h(:,cell), "
        "ndf_w2v, undf_w2v, map_w2v(:,cell), ndf_w2broken, undf_w2broken, "
        "map_w2broken(:,cell), ndf_w2trace, undf_w2trace, "
        "map_w2trace(:,cell), ndf_w2htrace, undf_w2htrace, "
        "map_w2htrace(:,cell), ndf_w2vtrace, undf_w2vtrace, "
        "map_w2vtrace(:,cell), ndf_wchi, undf_wchi, map_wchi(:,cell), "
        "ndf_any_w2, undf_any_w2, map_any_w2(:,cell))\n"
    )
    assert kern2_call in generated_code
    # Check loop bounds for kernel calls
    if not dist_mem:
        assert "loop0_stop = i2_proxy%vspace%get_ncell()\n" in generated_code
        assert "loop1_stop = f1_proxy%vspace%get_ncell()\n" in generated_code
    else:
        assert "loop0_stop = mesh%get_last_halo_cell(1)\n" in generated_code
        assert "loop1_stop = mesh%get_last_halo_cell(1)\n" in generated_code
    # Check that the field halo flags after the kernel calls
    if dist_mem:
        halo1_flags = (
            "    call i2_proxy%set_dirty()\n"
            "    call i3_proxy%set_dirty()\n"
            "    call i3_proxy%set_clean(1)\n"
            "    call i8_proxy%set_dirty()\n"
            "    call n7_proxy%set_dirty()\n"
            "    call n7_proxy%set_clean(1)\n"
        )
        halo2_flags = (
            "    call f1_proxy%set_dirty()\n"
            "    call f3_proxy%set_dirty()\n"
            "    call f3_proxy%set_clean(1)\n"
        )
        assert halo1_flags in generated_code
        assert halo2_flags in generated_code

    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_field_nlayers(tmp_path):
    '''Test for a kernel that has arguments with non-default values of
    NLAYERS and NDATA.

    '''
    psy, _ = get_invoke("1.5.6_single_invoke_nlayers_ndata.f90",
                        dist_mem=False, api=TEST_API, idx=0)
    output = str(psy.gen)

    # Check the lookups for the number of layers. There should be the default
    # value from the first field/op argument and then a second, custom value
    # for arguments three and six.
    expected = '''\
    ! Initialise number of layers
    nlayers_f1 = f1_proxy%vspace%get_nlayers()
    nlayers_shallow = f3_proxy%vspace%get_nlayers()
'''
    assert expected in output

    # Lookup for the number of data points per dof.
    expected = '''\
    ! Initialise number of data values per dof
    ndata_precip = f5_proxy%vspace%get_ndata()
'''
    assert expected in output

    # Check the dofmap lookups.
    expected = '''\
    ! Look-up dofmaps for each function space
    map_w1 => f1_proxy%vspace%get_whole_dofmap()
    map_w2 => f2_proxy%vspace%get_whole_dofmap()
    map_w2_shallow_1 => f3_proxy%vspace%get_whole_dofmap()
    map_w2__precip => f5_proxy%vspace%get_whole_dofmap()
    map_w2_shallow_precip => f6_proxy%vspace%get_whole_dofmap()

    ! Initialise number of DoFs for w1
    ndf_w1 = f1_proxy%vspace%get_ndf()
    undf_w1 = f1_proxy%vspace%get_undf()

    ! Initialise number of DoFs for w2
    ndf_w2 = f2_proxy%vspace%get_ndf()
    undf_w2 = f2_proxy%vspace%get_undf()

    ! Initialise number of DoFs for w2:shallow:1
    ndf_w2_shallow_1 = f3_proxy%vspace%get_ndf()
    undf_w2_shallow_1 = f3_proxy%vspace%get_undf()

    ! Initialise number of DoFs for w2::precip
    ndf_w2__precip = f5_proxy%vspace%get_ndf()
    undf_w2__precip = f5_proxy%vspace%get_undf()

    ! Initialise number of DoFs for w2:shallow:precip
    ndf_w2_shallow_precip = f6_proxy%vspace%get_ndf()
    undf_w2_shallow_precip = f6_proxy%vspace%get_undf()
'''
    assert expected in output

    # Check the kernel call.
    assert ("call testkern_nlayers_ndata_code("
            "nlayers_f1, nlayers_shallow, ndata_precip, a, "
            "f1_data, f2_data, f3_data, f4_data, f5_data, f6_data, "
            # Arg one is on W1
            "ndf_w1, undf_w1, map_w1(:,cell), "
            # Arg two is on W2
            "ndf_w2, undf_w2, map_w2(:,cell), "
            # Arg three (and four) are on w2 but with nlayers='shallow'
            "ndf_w2_shallow_1, undf_w2_shallow_1, map_w2_shallow_1(:,cell), "
            # Arg five is on w2 but has ndata='precip'
            "ndf_w2__precip, undf_w2__precip, map_w2__precip(:,cell), "
            # Arg six is on w2 but has nlayers='shallow' *and* ndata='precip'
            "ndf_w2_shallow_precip, undf_w2_shallow_precip, "
            "map_w2_shallow_precip(:,cell)"
            ")" in output)

    assert LFRicBuild(tmp_path).code_compiles(psy)


def test_field_nlayers_anydspace(tmp_path):
    '''Test for a multi-kernel invoke where there are arguments with
    non-default values of NLAYERS and NDATA, including those on
    ANY_DISCONTINUOUS_SPACE_*.

    '''
    psy, _ = get_invoke("1.5.7_multi_kernel_nlayers_ndata.f90",
                        dist_mem=False, api=TEST_API, idx=0)
    output = str(psy.gen)

    assert '''\
    ! Look-up dofmaps for each function space
    map_w1 => f1_proxy%vspace%get_whole_dofmap()
    map_w2 => f2_proxy%vspace%get_whole_dofmap()
    map_w2_shallow_1 => f3_proxy%vspace%get_whole_dofmap()
    map_w2__precip => f5_proxy%vspace%get_whole_dofmap()
    map_w2_shallow_precip => f6_proxy%vspace%get_whole_dofmap()
    map_ads1_df7_shallow_1 => df7_proxy%vspace%get_whole_dofmap()
    map_ads2_df8__precip => df8_proxy%vspace%get_whole_dofmap()
    map_ads1_df8_shallow_1 => df8_proxy%vspace%get_whole_dofmap()
    map_ads2_df9__precip => df9_proxy%vspace%get_whole_dofmap()''' in output

    # Field df8 is passed as the last argument to the second kernel
    # (ANY_DISCONTINUOUS_SPACE_2) but as the penultimate argument to the third
    # (ANY_DISCONTINUOUS_SPACE_1).
    assert '''\
    ! Initialise number of DoFs for ads2:df8::precip
    ndf_ads2_df8__precip = df8_proxy%vspace%get_ndf()
    undf_ads2_df8__precip = df8_proxy%vspace%get_undf()

    ! Initialise number of DoFs for ads1:df8:shallow:1
    ndf_ads1_df8_shallow_1 = df8_proxy%vspace%get_ndf()
    undf_ads1_df8_shallow_1 = df8_proxy%vspace%get_undf()''' in output

    assert '''\
    do cell = loop2_start, loop2_stop, 1
      call testkern_nlayers_ndata_anydspace_code(nlayers_f1, nlayers_shallow, \
ndata_precip, a, f1_data, df8_data, df9_data, ndf_w1, undf_w1, map_w1(:,cell),\
 ndf_ads1_df8_shallow_1, undf_ads1_df8_shallow_1, map_ads1_df8_shallow_1\
(:,cell), ndf_ads2_df9__precip, undf_ads2_df9__precip, map_ads2_df9__precip\
(:,cell))
    enddo''' in output

    assert LFRicBuild(tmp_path).code_compiles(psy)


def test_lfricfields_call_err():
    ''' Check that the LFRicFields constructor raises the expected internal
    error if it encounters an unrecognised intrinsic type of a field
    argument when generating a kernel call.

    '''
    _, invoke = get_invoke("1.5_single_invoke_fs.f90", api=TEST_API,
                           dist_mem=True, idx=0)
    kernel = invoke.schedule.coded_kernels()[0]
    # Sabotage the field argument to make it have an invalid intrinsic type
    fld_arg = kernel.arguments.args[0]
    fld_arg._intrinsic_type = "triple-type"
    message = (
        "Found unsupported intrinsic types for the field arguments "
        "['f1'] to Invoke 'invoke_0_testkern_fs_type'. Supported "
        "types are ['real', 'integer', 'logical'].")
    with pytest.raises(InternalError, match=re.escape(message)):
        LFRicFields(invoke).invoke_declarations()


@pytest.mark.parametrize("stencil", [None, "cross"])
def test_field_arg_lfricconst_properties(monkeypatch, stencil):
    """Check real and integer field properties with and without stencils."""
    if stencil:
        metadata = LFRicKernelMetadata(
            name="stencil_type", procedure_name="stencil_code",
            operates_on="cell_column",
            meta_args=(FieldArgMetadata("gh_real", "gh_inc", "w1"),
                       FieldArgMetadata("gh_real", "gh_read", "w2",
                                        stencil=stencil),
                       FieldArgMetadata("gh_integer", "gh_read", "w2",
                                        stencil=stencil)))
        kernel = LFRicKern()
        kernel.load_meta(metadata)
        real, integer = kernel.arguments.args[1:]
    else:
        _, invoke = get_invoke(
            "4.14_multikernel_invokes_real_int_field_fs.f90",
            api=TEST_API, dist_mem=True, idx=0)
        kernels = invoke.schedule.kernels()
        real = kernels[1].arguments.args[0]
        integer = kernels[0].arguments.args[0]

    assert real.module_name == "field_mod"
    assert real.data_type == "field_type"
    assert real.proxy_data_type == "field_proxy_type"
    assert real.intrinsic_type == "real"
    assert real.precision == "r_def"
    assert integer.module_name == "integer_field_mod"
    assert integer.data_type == "integer_field_type"
    assert integer.proxy_data_type == "integer_field_proxy_type"
    assert integer.intrinsic_type == "integer"
    assert integer.precision == "i_def"

    monkeypatch.setattr(integer, "_intrinsic_type", "black")
    message = (
        f"Expected one of {LFRicConstants().VALID_FIELD_INTRINSIC_TYPES} "
        f"intrinsic types for a field argument but found 'black'.")
    with pytest.raises(InternalError, match=re.escape(message)):
        integer._init_data_type_properties(None, False)


@pytest.mark.parametrize("filename, loop_index, halo_count, fields", [
    ("1_single_invoke_w3.f90", 0, 3, [(4, "w3", True)]),
    ("1_single_invoke_wtheta.f90", 0, 0, [(0, "wtheta", True)]),
    ("1_single_invoke_w2v.f90", 0, 0, [(0, "w2v", True)]),
    ("1.5.1_single_invoke_write_multi_fs.f90", 12, 1,
     [(7, "w2broken", True), (11, "w2vtrace", True), (4, "wchi", False)]),
    ("1_single_invoke_any_discontinuous_space.f90", 0, 2,
     [(0, "any_discontinuous_space_1", True)]),
    ("11_any_space.f90", 4, 1, [(0, "any_space_1", False)]),
    ("1_single_invoke.f90", 3, 1, [(1, "w1", False)]),
    ("1.5.4_single_invoke_write_anyspace_w2trace.f90", 6, 2,
     [(3, "w2trace", False), (7, "w2htrace", False)]),
])
def test_field_arg_discontinuous(monkeypatch, annexed, filename, loop_index,
                                 halo_count, fields):
    """Check field continuity with and without computing annexed DoFs."""
    api_config = Config.get().api_conf(TEST_API)
    monkeypatch.setattr(api_config, "_compute_annexed_dofs", annexed)
    _, invoke = get_invoke(filename, api=TEST_API, dist_mem=True, idx=0)
    # Extra halo exchanges precede the loop when annexed DoFs are omitted.
    if not annexed:
        loop_index += halo_count
    kernel = invoke.schedule.children[loop_index].loop_body[0]
    for index, space, discontinuous in fields:
        field = kernel.arguments.args[index]
        assert field.space == space
        assert field.discontinuous is discontinuous
