! -----------------------------------------------------------------------------
! SPDX-FileCopyrightText: Copyright (c) 2026 Science and Technology
!                         Facilities Council
! SPDX-License-Identifier: BSD-3-Clause
! See the full LICENSE file in the project root for details.
! -----------------------------------------------------------------------

program single_invoke

  ! Description: point-wise operation (divide fields) where one of the
  ! arguments is an element of a field vector (a collection) specified
  ! in an invoke call.
  use field_mod, only: field_type
  use field_vector_mod, only: field_vector_type

  implicit none

  type(field_type) :: f1, f2
  type(field_vector_type) :: fvec

  call invoke( X_divideby_Y(f2, f1, fvec%vector(1)) )

end program single_invoke
