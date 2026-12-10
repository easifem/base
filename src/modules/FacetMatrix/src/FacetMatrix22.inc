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

PUBLIC :: FacetMatrix22

!----------------------------------------------------------------------------
!                                                              FacetMatrix22
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the trial function, for VMS-FEM for CFD.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the pressure test function
! with the pressure trial function.
! The integral runs over the facet.
! This version uses `tau = 1`.
!
! Let `nns1` be the number of shape functions `N` and `nns2` the number
! of rows of `dNdXt` in `elemsd`. The result has shape `(nns2, nns1)`.
! Row `I` belongs to the test function and column `J` to the trial
! function.
!
! Formula:
!   $$
!   A^{IJ} = \int_{\Gamma_{e}} \tau\,
!   \left({\bf n}\cdot\nabla N^{I}\right) N^{J}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix22_test_1.F90)
!
! See also: [[FacetMatrix22_2]], [[FacetMatrix22_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix22_1( elemsd ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix of shape `(nns2, nns1)`
END FUNCTION FacetMatrix22_1
END INTERFACE

INTERFACE FacetMatrix22
  MODULE PROCEDURE FacetMatrix22_1
END INTERFACE FacetMatrix22

!----------------------------------------------------------------------------
!                                                              FacetMatrix22
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the trial function, scaled by a constant.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the pressure test function
! with the pressure trial function.
! The integral runs over the facet.
! This version uses a constant `tau` given by `tauvar`.
!
! Let `nns1` be the number of shape functions `N` and `nns2` the number
! of rows of `dNdXt` in `elemsd`. The result has shape `(nns2, nns1)`.
! Row `I` belongs to the test function and column `J` to the trial
! function.
!
! Formula:
!   $$
!   A^{IJ} = \int_{\Gamma_{e}} \tau\,
!   \left({\bf n}\cdot\nabla N^{I}\right) N^{J}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix22_test_1.F90)
!
! See also: [[FacetMatrix22_1]], [[FacetMatrix22_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix22_2( elemsd, tauvar ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: tauvar
  !! constant stabilisation parameter `tau`
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix of shape `(nns2, nns1)`
END FUNCTION FacetMatrix22_2
END INTERFACE

INTERFACE FacetMatrix22
  MODULE PROCEDURE FacetMatrix22_2
END INTERFACE FacetMatrix22

!----------------------------------------------------------------------------
!                                                              FacetMatrix22
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the trial function, scaled by a variable.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the pressure test function
! with the pressure trial function.
! The integral runs over the facet.
! This version takes `tau` as `FEVariable_`.
! It interpolates `tauvar` at the quadrature points.
!
! Let `nns1` be the number of shape functions `N` and `nns2` the number
! of rows of `dNdXt` in `elemsd`. The result has shape `(nns2, nns1)`.
! Row `I` belongs to the test function and column `J` to the trial
! function.
!
! Formula:
!   $$
!   A^{IJ} = \int_{\Gamma_{e}} \tau\,
!   \left({\bf n}\cdot\nabla N^{I}\right) N^{J}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix22_test_1.F90)
!
! See also: [[FacetMatrix22_1]], [[FacetMatrix22_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix22_3( elemsd, tauvar ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilisation parameter `tau` as a finite element variable
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix of shape `(nns2, nns1)`
END FUNCTION FacetMatrix22_3
END INTERFACE

INTERFACE FacetMatrix22
  MODULE PROCEDURE FacetMatrix22_3
END INTERFACE FacetMatrix22
