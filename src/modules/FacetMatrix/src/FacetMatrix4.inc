! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

PUBLIC :: FacetMatrix4

!----------------------------------------------------------------------------
!                                                              FacetMatrix4
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of a scalar shape function against the viscous
!   traction for VMS-FEM for CFD, with `mu = 1` and `tau = 1`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples a scalar shape function with the viscous traction.
!
! Rows come from the shape functions.
! Columns come from the gradients of the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness`.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns2` rows and `nns1` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns2` rows and `nsd * nns1` columns.
!
! @note
! This variant uses `mu = 1` and `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ \int_{\Gamma_{e}\bigcap\Gamma^{h}}
!   \tau_{E1}N_{J}n_{i}G_{12}(J,i,j)dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix4_test_1.F90)
!
! See also: [[FacetMatrix4_2]], [[FacetMatrix3_1]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix4_1( elemsd, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! 1 puts the component index in the rows, other values in the columns
END FUNCTION FacetMatrix4_1
END INTERFACE

INTERFACE FacetMatrix4
  MODULE PROCEDURE FacetMatrix4_1
END INTERFACE FacetMatrix4

!----------------------------------------------------------------------------
!                                                              FacetMatrix4
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of a scalar shape function against the viscous
!   traction for VMS-FEM for CFD, with constant `mu` and `tau = 1`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples a scalar shape function with the viscous traction.
!
! Rows come from the shape functions.
! Columns come from the gradients of the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu`.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns2` rows and `nns1` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns2` rows and `nsd * nns1` columns.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ \int_{\Gamma_{e}\bigcap\Gamma^{h}}
!   \tau_{E1}N_{J}n_{i}G_{12}(J,i,j)dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix4_test_1.F90)
!
! See also: [[FacetMatrix4_1]], [[FacetMatrix4_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix4_2( elemsd, mu, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! constant coefficient
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! 1 puts the component index in the rows, other values in the columns
END FUNCTION FacetMatrix4_2
END INTERFACE

INTERFACE FacetMatrix4
  MODULE PROCEDURE FacetMatrix4_2
END INTERFACE FacetMatrix4

!----------------------------------------------------------------------------
!                                                              FacetMatrix4
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of a scalar shape function against the viscous
!   traction for VMS-FEM for CFD, with constant `mu` and variable `tau`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples a scalar shape function with the viscous traction.
!
! Rows come from the shape functions.
! Columns come from the gradients of the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu * tau`.
! The value `tau` is `tauvar` interpolated at the quadrature point.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns2` rows and `nns1` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns2` rows and `nsd * nns1` columns.
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ \int_{\Gamma_{e}\bigcap\Gamma^{h}}
!   \tau_{E1}N_{J}n_{i}G_{12}(J,i,j)dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix4_test_1.F90)
!
! See also: [[FacetMatrix4_2]], [[FacetMatrix4_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix4_3( elemsd, mu, tauvar, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! constant coefficient
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, given at the quadrature points
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! 1 puts the component index in the rows, other values in the columns
END FUNCTION FacetMatrix4_3
END INTERFACE

INTERFACE FacetMatrix4
  MODULE PROCEDURE FacetMatrix4_3
END INTERFACE FacetMatrix4

!----------------------------------------------------------------------------
!                                                              FacetMatrix4
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of a scalar shape function against the viscous
!   traction for VMS-FEM for CFD, with variable `mu` and `tau = 1`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples a scalar shape function with the viscous traction.
!
! Rows come from the shape functions.
! Columns come from the gradients of the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu`.
! The value `mu` is the argument `mu` interpolated at the point.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns2` rows and `nns1` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns2` rows and `nsd * nns1` columns.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ \int_{\Gamma_{e}\bigcap\Gamma^{h}}
!   \tau_{E1}N_{J}n_{i}G_{12}(J,i,j)dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix4_test_1.F90)
!
! See also: [[FacetMatrix4_1]], [[FacetMatrix4_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix4_4( elemsd, mu, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! coefficient, given at the quadrature points
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix4_4
END INTERFACE

INTERFACE FacetMatrix4
  MODULE PROCEDURE FacetMatrix4_4
END INTERFACE FacetMatrix4

!----------------------------------------------------------------------------
!                                                              FacetMatrix4
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of a scalar shape function against the viscous
!   traction for VMS-FEM for CFD, with variable `mu` and `tau`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples a scalar shape function with the viscous traction.
!
! Rows come from the shape functions.
! Columns come from the gradients of the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu * tau`.
! The values `mu` and `tau` are the arguments `mu` and `tauvar`,
! interpolated at the point.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns2` rows and `nns1` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns2` rows and `nsd * nns1` columns.
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ \int_{\Gamma_{e}\bigcap\Gamma^{h}}
!   \tau_{E1}N_{J}n_{i}G_{12}(J,i,j)dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix4_test_1.F90)
!
! See also: [[FacetMatrix4_3]], [[FacetMatrix4_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix4_5( elemsd, mu, tauvar, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! coefficient, given at the quadrature points
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, given at the quadrature points
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix4_5
END INTERFACE

INTERFACE FacetMatrix4
  MODULE PROCEDURE FacetMatrix4_5
END INTERFACE FacetMatrix4
