# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2017-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""
Module containing pytest tests for PSy-layer code generation for the
LFRic scalar arguments.
"""

import os
import re
from pathlib import Path

import pytest

from psyclone.domain.lfric import (
    LFRicConstants,
    LFRicKern,
    LFRicScalarArgs,
    LFRicScalarArrayArgs,
)
from psyclone.domain.lfric.kernel import (
    FieldArgMetadata,
    LFRicKernelMetadata,
    ScalarArgMetadata,
)
from psyclone.errors import InternalError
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


def test_real_scalar(tmpdir):
    """Tests that we generate correct code when a kernel takes a single,
    real scalar argument (plus fields).

    """
    psy, _ = get_invoke(
        "1_single_invoke.f90", api=TEST_API, idx=0, dist_mem=True
    )
    generated_code = str(psy.gen)

    assert "use testkern_mod, only : testkern_code\n" in generated_code

    expected = (
        "  subroutine invoke_0_testkern_type(a, f1, f2, m1, m2)\n"
        "    use mesh_mod, only : mesh_type\n"
        "    use constants_mod, only : i_def\n"
        "    integer(kind=i_def) :: cell\n"
        "    integer(kind=i_def) :: loop0_start\n"
        "    integer(kind=i_def) :: loop0_stop\n"
        "    integer(kind=i_def) :: max_halo_depth_mesh\n"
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
        "    type(mesh_type), pointer :: mesh => null()\n"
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
        "      call testkern_code(nlayers_f1, a, f1_data, f2_data,"
        " m1_data, m2_data, ndf_w1, undf_w1, map_w1(:,cell), "
        "ndf_w2, undf_w2, map_w2(:,cell), ndf_w3, undf_w3, map_w3(:,cell))\n"
    )
    assert expected in generated_code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_int_scalar(tmpdir):
    """Tests that we generate correct code when a kernel takes a single,
    integer scalar argument (plus fields).

    """
    psy, _ = get_invoke(
        "1.6.1_single_invoke_1_int_scalar.f90",
        dist_mem=True,
        api=TEST_API,
        idx=0,
    )
    generated_code = str(psy.gen)

    assert (
        "use testkern_one_int_scalar_mod, only : "
        "testkern_one_int_scalar_code\n" in generated_code
    )

    expected = (
        "  subroutine invoke_0_testkern_one_int_scalar_type"
        "(f1, iflag, f2, m1, m2)\n"
        "    use mesh_mod, only : mesh_type\n"
        "    integer(kind=i_def) :: cell\n"
        "    integer(kind=i_def) :: loop0_start\n"
        "    integer(kind=i_def) :: loop0_stop\n"
        "    integer(kind=i_def) :: max_halo_depth_mesh\n"
        "    integer(kind=i_def) :: ndf_w1\n"
        "    integer(kind=i_def) :: ndf_w2\n"
        "    integer(kind=i_def) :: ndf_w3\n"
        "    integer(kind=i_def) :: nlayers_f1\n"
        "    integer(kind=i_def) :: undf_w1\n"
        "    integer(kind=i_def) :: undf_w2\n"
        "    integer(kind=i_def) :: undf_w3\n"
        "    integer(kind=i_def), intent(in) :: iflag\n"
        "    integer(kind=i_def), pointer :: map_w1(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w2(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w3(:,:) => null()\n"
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
        "    type(mesh_type), pointer :: mesh => null()\n"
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
        "      call testkern_one_int_scalar_code(nlayers_f1, f1_data, "
        "iflag, f2_data, m1_data, m2_data, ndf_w1, undf_w1, "
        "map_w1(:,cell), ndf_w2, undf_w2, map_w2(:,cell), ndf_w3, undf_w3, "
        "map_w3(:,cell))\n"
    )
    assert expected in generated_code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_two_real_scalars(tmpdir):
    """Tests that we generate correct code when a kernel has two real,
    scalar arguments.

    """
    psy, _ = get_invoke(
        "1.9_single_invoke_2_real_scalars.f90",
        api=TEST_API,
        dist_mem=True,
        idx=0,
    )
    generated_code = str(psy.gen)

    assert (
        "use testkern_two_real_scalars_mod, only : "
        "testkern_two_real_scalars_code\n" in generated_code
    )

    expected = (
        "  subroutine invoke_0_testkern_two_real_scalars_type(a, f1, f2, "
        "m1, m2, b)\n"
        "    use mesh_mod, only : mesh_type\n"
        "    use constants_mod, only : i_def\n"
        "    integer(kind=i_def) :: cell\n"
        "    integer(kind=i_def) :: loop0_start\n"
        "    integer(kind=i_def) :: loop0_stop\n"
        "    integer(kind=i_def) :: max_halo_depth_mesh\n"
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
        "    real(kind=r_def), intent(in) :: b\n"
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
        "    type(mesh_type), pointer :: mesh => null()\n"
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
        "      call testkern_two_real_scalars_code(nlayers_f1, a, "
        "f1_data, f2_data, m1_data, m2_data, "
        "b, ndf_w1, undf_w1, map_w1(:,cell), ndf_w2, undf_w2, "
        "map_w2(:,cell), ndf_w3, undf_w3, map_w3(:,cell))\n"
    )
    assert expected in generated_code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_two_int_scalars(tmpdir):
    """Tests that we generate correct code when a kernel has two integer,
    scalar arguments.

    """
    psy, _ = get_invoke(
        "1.6_single_invoke_2_int_scalars.f90",
        api=TEST_API,
        dist_mem=True,
        idx=0,
    )
    generated_code = str(psy.gen)

    assert (
        "use testkern_two_int_scalars_mod, only : "
        "testkern_two_int_scalars_code\n" in generated_code
    )

    expected = (
        "  subroutine invoke_0(iflag, f1, f2, m1, m2, istep)\n"
        "    use mesh_mod, only : mesh_type\n"
        "    integer(kind=i_def) :: cell\n"
        "    integer(kind=i_def) :: loop0_start\n"
        "    integer(kind=i_def) :: loop0_stop\n"
        "    integer(kind=i_def) :: loop1_start\n"
        "    integer(kind=i_def) :: loop1_stop\n"
        "    integer(kind=i_def) :: max_halo_depth_mesh\n"
        "    integer(kind=i_def) :: ndf_w1\n"
        "    integer(kind=i_def) :: ndf_w2\n"
        "    integer(kind=i_def) :: ndf_w3\n"
        "    integer(kind=i_def) :: nlayers_f1\n"
        "    integer(kind=i_def) :: undf_w1\n"
        "    integer(kind=i_def) :: undf_w2\n"
        "    integer(kind=i_def) :: undf_w3\n"
        "    integer(kind=i_def), intent(in) :: iflag\n"
        "    integer(kind=i_def), intent(in) :: istep\n"
        "    integer(kind=i_def), pointer :: map_w1(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w2(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w3(:,:) => null()\n"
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
        "    type(mesh_type), pointer :: mesh => null()\n"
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
        "    ! Set-up all of the loop bounds\n"
        "    loop0_start = 1\n"
        "    loop0_stop = mesh%get_last_halo_cell(1)\n"
        "    loop1_start = 1\n"
        "    loop1_stop = mesh%get_last_halo_cell(1)\n"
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
        "      call testkern_two_int_scalars_code(nlayers_f1, iflag, "
        "f1_data, f2_data, m1_data, m2_data, istep, "
        "ndf_w1, undf_w1, map_w1(:,cell), ndf_w2, undf_w2, map_w2(:,cell), "
        "ndf_w3, undf_w3, map_w3(:,cell))\n"
    )
    assert expected in generated_code
    # Check that we pass iflag by value in the second kernel call
    expected = (
        "    do cell = loop1_start, loop1_stop, 1\n"
        "      call testkern_two_int_scalars_code(nlayers_f1, 1, "
        "f1_data, f2_data, m1_data, m2_data, iflag, "
        "ndf_w1, undf_w1, map_w1(:,cell), ndf_w2, undf_w2, map_w2(:,cell), "
        "ndf_w3, undf_w3, map_w3(:,cell))\n"
    )
    assert expected in generated_code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_three_scalars(tmpdir):
    """Tests that we generate correct code when a kernel has all three
    types of valid scalar argument: 'real', 'integer' and 'logical'.

    """
    psy, _ = get_invoke(
        "1.7_single_invoke_3scalar.f90", api=TEST_API, dist_mem=True, idx=0
    )

    generated_code = str(psy.gen)
    expected = (
        "module single_invoke_psy\n"
        "  use constants_mod, only : i_def, l_def, r_def\n"
        "  use field_mod, only : field_proxy_type, field_type\n"
        "  use testkern_three_scalars_mod, only : "
        "testkern_three_scalars_code\n"
        "  implicit none\n"
        "  public\n"
        "\n"
        "  contains\n"
        "  subroutine invoke_0_testkern_three_scalars_type(a, f1, f2, m1, "
        "m2, lswitch, istep)\n"
        "    use mesh_mod, only : mesh_type\n"
        "    integer(kind=i_def) :: cell\n"
        "    integer(kind=i_def) :: loop0_start\n"
        "    integer(kind=i_def) :: loop0_stop\n"
        "    integer(kind=i_def) :: max_halo_depth_mesh\n"
        "    integer(kind=i_def) :: ndf_w1\n"
        "    integer(kind=i_def) :: ndf_w2\n"
        "    integer(kind=i_def) :: ndf_w3\n"
        "    integer(kind=i_def) :: nlayers_f1\n"
        "    integer(kind=i_def) :: undf_w1\n"
        "    integer(kind=i_def) :: undf_w2\n"
        "    integer(kind=i_def) :: undf_w3\n"
        "    integer(kind=i_def), intent(in) :: istep\n"
        "    integer(kind=i_def), pointer :: map_w1(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w2(:,:) => null()\n"
        "    integer(kind=i_def), pointer :: map_w3(:,:) => null()\n"
        "    logical(kind=l_def), intent(in) :: lswitch\n"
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
        "    type(mesh_type), pointer :: mesh => null()\n"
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
        "      call testkern_three_scalars_code(nlayers_f1, a, f1_data, "
        "f2_data, m1_data, m2_data, lswitch, istep, ndf_w1, undf_w1, "
        "map_w1(:,cell), ndf_w2, undf_w2, map_w2(:,cell), ndf_w3, undf_w3,"
        " map_w3(:,cell))\n"
    )
    assert expected in generated_code
    assert LFRicBuild(tmpdir).code_compiles(psy)


def test_scalar_array(tmp_path: Path, dist_mem: bool):
    """Tests that we generate correct code when a kernel has all three
    types of valid scalar array argument: 'real', 'integer' and 'logical'.

    """
    psy, invoke = get_invoke(
        "28.scalar_array_invoke.f90", TEST_API, dist_mem=dist_mem, idx=0
    )

    generated_code = str(psy.gen)
    # Note that 'dims_integer_array' is a scalar argument, deliberately named
    # to clash with the local array that PSyclone will create to hold the
    # dimensions of the scalar-array argument named 'integer_array'.
    expected_subroutine = (
        "  subroutine invoke_0(f1, real_array, logical_array, integer_array, "
        "dims_integer_array, a, f2, f3, f4, b)\n"
    )
    assert expected_subroutine in generated_code

    expected_declarations = """\
    integer(kind=i_def), dimension(1) :: dims_logical_array
    integer(kind=i_def), dimension(2) :: dims_real_array
    integer(kind=i_def), dimension(4) :: dims_integer_array_1"""
    assert expected_declarations in generated_code
    assert (
        """\
    integer(kind=i_def), intent(in) :: a
    integer(kind=i_def), intent(in) :: b
    integer(kind=i_def), intent(in) :: dims_integer_array"""
        in generated_code
    )

    assert (
        "real(kind=r_def), dimension(:,:), intent(in) :: real_array"
        in generated_code
    )
    assert (
        "integer(kind=i_def), dimension(:,:,:,:), intent(in) :: integer_array"
        in generated_code
    )
    assert (
        "logical(kind=l_def), dimension(:), intent(in) :: logical_array"
        in generated_code
    )

    expected_init = (
        "    ! Store dimensions of ScalarArray arguments\n"
        "    dims_real_array = SHAPE(real_array)\n"
        "    dims_logical_array = SHAPE(logical_array)\n"
        "    dims_integer_array_1 = SHAPE(integer_array)\n"
    )
    assert expected_init in generated_code

    expected_calls = (
        (
            "    do cell = loop0_start, loop0_stop, 1\n"
            "      call testkern_scalar_array_code(nlayers_f1, f1_data, "
            "dims_real_array, real_array, dims_logical_array, logical_array, "
            "dims_integer_array_1, integer_array, dims_integer_array, ndf_w1, "
            "undf_w1, map_w1(:,cell))\n"
            "    enddo\n"
        ),
        (
            "    do cell = loop1_start, loop1_stop, 1\n"
            "      call testkern_two_int_scalars_code(nlayers_f1, a, f1_data, "
            "f2_data, f3_data, f4_data, b, ndf_w1, undf_w1, map_w1(:,cell), "
            "ndf_w2, undf_w2, map_w2(:,cell), ndf_w3, undf_w3, "
            "map_w3(:,cell))\n"
            "    enddo\n"
        ),
    )
    assert expected_calls[0] in generated_code
    assert expected_calls[1] in generated_code
    assert LFRicBuild(tmp_path).code_compiles(psy)


@pytest.mark.parametrize("filename, collection, index, message", [
    ("1.7_single_invoke_3scalar.f90", LFRicScalarArgs, 0,
     "Found unsupported intrinsic types for the scalar arguments "
     "['a'] to Invoke 'invoke_0_testkern_three_scalars_type'. "
     "Supported types are ['real', 'integer', 'logical']."),
    ("28.scalar_array_invoke.f90", LFRicScalarArrayArgs, 1,
     "Found unsupported intrinsic types for the ScalarArray arguments "
     "['real_array'] to Invoke 'invoke_0'. Supported types are "
     "['real', 'integer', 'logical']."),
])
def test_invalid_scalar_intrinsic_type(filename, collection, index, message):
    """Identify unsupported scalar and array types in invoke declarations."""
    _, invoke = get_invoke(filename, api=TEST_API, dist_mem=True, idx=0)
    kernel = invoke.schedule.coded_kernels()[0]
    kernel.arguments.args[index]._intrinsic_type = "double-type"
    with pytest.raises(InternalError, match=re.escape(message)):
        collection(invoke).invoke_declarations()


def test_lfricscalarargs_mp():
    """Import both scalar precisions used by a mixed-precision kernel."""
    psy, _ = get_invoke("1.6.4_scalar_mixed_prec.f90",
                        api=TEST_API, dist_mem=True, idx=0)
    assert "use constants_mod, only : r_def, roo_def\n" in str(psy.gen).lower()


def test_scalar_arg_lfricconst_properties(monkeypatch):
    """Check scalar argument properties when loading kernel metadata."""
    metadata = LFRicKernelMetadata(
        name="testkern_qr_type", procedure_name="testkern_qr_code",
        operates_on="cell_column",
        meta_args=(FieldArgMetadata("gh_real", "gh_inc", "w1"),
                   ScalarArgMetadata("gh_real", "gh_read"),
                   ScalarArgMetadata("gh_integer", "gh_read"),
                   ScalarArgMetadata("gh_logical", "gh_read")))
    kernel = LFRicKern()
    kernel.load_meta(metadata)
    for index, intrinsic, precision in [(1, "real", "r_def"),
                                        (2, "integer", "i_def"),
                                        (3, "logical", "l_def")]:
        arg = kernel.arguments.args[index]
        assert arg.module_name is None
        assert arg.data_type is None
        assert arg.proxy_data_type is None
        assert arg.intrinsic_type == intrinsic
        assert arg.precision == precision

    logical = kernel.arguments.args[3]
    monkeypatch.setattr(logical, "_intrinsic_type", "tabby")
    message = (
        f"Expected one of {LFRicConstants().VALID_INTRINSIC_TYPES} intrinsic "
        f"types for a scalar argument but found 'tabby' in the metadata of "
        f"kernel testkern_qr_code for argument lscalar_4.")
    with pytest.raises(InternalError, match=re.escape(message)):
        logical._init_data_type_properties(None)


def test_scalar_reduction_lfricconst_properties():
    """Check the type and precision of a real scalar reduction argument."""
    _, invoke = get_invoke("15.9.1_X_innerproduct_Y_builtin.f90",
                           api=TEST_API, dist_mem=True, idx=0)
    reduction_arg = invoke.schedule.kernels()[0].arguments.args[0]
    assert reduction_arg.module_name == "scalar_mod"
    assert reduction_arg.data_type == "scalar_type"
    assert reduction_arg.proxy_data_type is None
    assert reduction_arg.intrinsic_type == "real"
    assert reduction_arg.precision == "r_def"
