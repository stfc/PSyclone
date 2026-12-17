# -----------------------------------------------------------------------------
# SPDX-FileCopyrightText: Copyright (c) 2020-2026 Science and Technology
#                         Facilities Council
# SPDX-License-Identifier: BSD-3-Clause
# See the full LICENSE file in the project root for details.
# -----------------------------------------------------------------------------

"""
Module containing pytest tests for the mesh-property support in the kernel-stub
generation functionality with the LFRic API.
"""

import os

from psyclone.domain.common.kernel import Kernel
from psyclone.domain.lfric import LFRicKern
from psyclone.domain.lfric.kernel import LFRicKernelMetadata

# Constants
BASE_PATH = os.path.join(
    os.path.dirname(
        os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
    ),
    "test_files",
    "lfric",
)
TEST_API = "lfric"

MESH_PROP_MDATA = """
module testkern_mesh_prop_quad_mod
  type, extends(kernel_type) :: testkern_mesh_prop_quad_type
    type(arg_type), dimension(2) :: meta_args =       &
        (/ arg_type(gh_field, gh_real, gh_read,  w1), &
           arg_type(gh_field, gh_real, gh_write, wtheta) /)
    type(func_type), dimension(2) :: meta_funcs = &
        (/ func_type(w1, gh_basis),  &
           func_type(wtheta, gh_basis) /)
    type(mesh_data_type), dimension(1) :: meta_mesh = &
        (/ mesh_data_type(adjacent_face) /)
    type(reference_element_data_type), dimension(2) ::               &
      meta_reference_element =                                       &
        (/ reference_element_data_type(normals_to_horizontal_faces), &
           reference_element_data_type(outward_normals_to_faces) /)
     integer :: operates_on = cell_column
     integer :: gh_shape = gh_quadrature_xyoz
   contains
     procedure, nopass :: code => testkern_mesh_prop_quad_code
  end type testkern_mesh_prop_quad_type
contains
  subroutine testkern_mesh_prop_quad_code()
  end subroutine testkern_mesh_prop_quad_code
end module testkern_mesh_prop_quad_mod
"""


def test_mesh_prop_stub_gen(fortran_writer, fortran_reader):
    """ Check that correct kernel stub code is produced when the kernel
    metadata contains a mesh property. """
    psyir = fortran_reader.psyir_from_file(
        os.path.join(BASE_PATH, "testkern_mesh_prop_mod.F90"))
    metadata = Kernel.create_from_psyir(LFRicKernelMetadata, psyir).metadata
    kernel = LFRicKern()
    kernel.load_meta(metadata)
    gen = fortran_writer(kernel.gen_stub)

    assert (
        """\
module testkern_mesh_prop_mod
  implicit none
  public

  contains
  subroutine testkern_mesh_prop_code(nlayers_field_2, rscalar_1, field_2_w1, \
ndf_w1, undf_w1, map_w1, nfaces_re_h, adjacent_face)
    use constants_mod
    integer(kind=i_def), intent(in) :: ndf_w1
    integer(kind=i_def), intent(in) :: nfaces_re_h
    integer(kind=i_def), intent(in) :: nlayers_field_2
    integer(kind=i_def), intent(in) :: undf_w1
    real(kind=r_def), intent(in) :: rscalar_1
    integer(kind=i_def), dimension(ndf_w1), intent(in) :: map_w1
    integer(kind=i_def), dimension(nfaces_re_h), intent(in) :: adjacent_face
    real(kind=r_def), dimension(undf_w1), intent(inout) :: field_2_w1


  end subroutine testkern_mesh_prop_code

end module testkern_mesh_prop_mod
"""
        == gen
    )


def test_mesh_props_quad_stub_gen(fortran_writer, fortran_reader):
    """ Check that correct stub code is produced when the kernel metadata
    specifies both mesh and quadrature properties (quadrature
    properties should be placed at the end of subroutine argument list). """
    psyir = fortran_reader.psyir_from_source(MESH_PROP_MDATA)
    metadata = Kernel.create_from_psyir(LFRicKernelMetadata, psyir).metadata
    kernel = LFRicKern()
    kernel.load_meta(metadata)
    gen = fortran_writer(kernel.gen_stub)

    assert (
        """\
module testkern_mesh_prop_quad_mod
  implicit none
  public

  contains
  subroutine testkern_mesh_prop_quad_code(nlayers_field_1, field_1_w1, \
field_2_wtheta, ndf_w1, undf_w1, map_w1, basis_w1_qr_xyoz, ndf_wtheta, \
undf_wtheta, map_wtheta, basis_wtheta_qr_xyoz, nfaces_re_h, nfaces_re, \
normals_to_horiz_faces, out_normals_to_faces, adjacent_face, np_xy_qr_xyoz, \
np_z_qr_xyoz, weights_xy_qr_xyoz, weights_z_qr_xyoz)
    use constants_mod
    integer(kind=i_def), intent(in) :: ndf_w1
    integer(kind=i_def), intent(in) :: ndf_wtheta
    integer(kind=i_def), intent(in) :: nfaces_re
    integer(kind=i_def), intent(in) :: nfaces_re_h
    integer(kind=i_def), intent(in) :: nlayers_field_1
    integer(kind=i_def), intent(in) :: np_xy_qr_xyoz
    integer(kind=i_def), intent(in) :: np_z_qr_xyoz
    integer(kind=i_def), intent(in) :: undf_w1
    integer(kind=i_def), intent(in) :: undf_wtheta
    integer(kind=i_def), dimension(ndf_w1), intent(in) :: map_w1
    integer(kind=i_def), dimension(ndf_wtheta), intent(in) :: map_wtheta
    integer(kind=i_def), dimension(nfaces_re_h), intent(in) :: adjacent_face
    real(kind=r_def), dimension(1,ndf_wtheta,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_wtheta_qr_xyoz
    real(kind=r_def), dimension(3,ndf_w1,np_xy_qr_xyoz,np_z_qr_xyoz), \
intent(in) :: basis_w1_qr_xyoz
    real(kind=r_def), dimension(3,nfaces_re), intent(in) :: \
out_normals_to_faces
    real(kind=r_def), dimension(3,nfaces_re_h), intent(in) :: \
normals_to_horiz_faces
    real(kind=r_def), dimension(np_xy_qr_xyoz), intent(in) :: \
weights_xy_qr_xyoz
    real(kind=r_def), dimension(np_z_qr_xyoz), intent(in) :: weights_z_qr_xyoz
    real(kind=r_def), dimension(undf_w1), intent(in) :: field_1_w1
    real(kind=r_def), dimension(undf_wtheta), intent(inout) :: field_2_wtheta


  end subroutine testkern_mesh_prop_quad_code

end module testkern_mesh_prop_quad_mod
"""
        == gen
    )
