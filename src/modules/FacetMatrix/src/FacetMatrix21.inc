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

PUBLIC :: FacetMatrix21

!----------------------------------------------------------------------------
!                                                              FacetMatrix21
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of a pressure test function against the normal
!   derivative of the pressure, for VMS-FEM for CFD
!
! Returns the facet matrix with entries
! `int N^I n . grad N^J dS` over the facet.
! Here `N^I` is a shape function, and `n` is the facet normal.
! This version uses no weight, so `tau` is 1.
!
! The matrix has one row and one column per node of the element.
!
! Formula:
!   $$
!   \begin{aligned}\int_{\Gamma_{e}}\tau\delta p{\bf n}\cdot\nabla pdS &
!   =\delta p_{I}\left(\int_{\Gamma_{e}}\tau N^{I}{\bf n}\cdot\nabla N^{J}
!   dS\right)p_{J}\end{aligned}
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix21_test_1.F90)
!
! See also: [[FacetMatrix21_2]], [[FacetMatrix21_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix21_1( elemsd ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet, including the normal
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix, shape `(nns, nns)`
END FUNCTION FacetMatrix21_1
END INTERFACE

INTERFACE FacetMatrix21
  MODULE PROCEDURE FacetMatrix21_1
END INTERFACE FacetMatrix21

!----------------------------------------------------------------------------
!                                                              FacetMatrix21
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of a pressure test function against the
!   normal derivative of the pressure, with a constant weight
!
! Returns the facet matrix of [[FacetMatrix21_1]], multiplied by the
! constant stabilization parameter `tauvar`.
!
! Formula:
!   $$
!   \begin{aligned}\int_{\Gamma_{e}}\tau\delta p{\bf n}\cdot\nabla pdS &
!   =\delta p_{I}\left(\int_{\Gamma_{e}}\tau N^{I}{\bf n}\cdot\nabla N^{J}
!   dS\right)p_{J}\end{aligned}
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix21_test_1.F90)
!
! See also: [[FacetMatrix21_1]], [[FacetMatrix21_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix21_2( elemsd, tauvar ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet, including the normal
  REAL( DFP ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, constant on the facet
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix, shape `(nns, nns)`
END FUNCTION FacetMatrix21_2
END INTERFACE

INTERFACE FacetMatrix21
  MODULE PROCEDURE FacetMatrix21_2
END INTERFACE FacetMatrix21

!----------------------------------------------------------------------------
!                                                              FacetMatrix21
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of a pressure test function against the
!   normal derivative of the pressure, with a variable weight
!
! Returns the facet matrix of [[FacetMatrix21_1]], weighted by the
! stabilization parameter `tauvar`.
! The code interpolates `tauvar` at the quadrature points of the facet.
!
! Formula:
!   $$
!   \begin{aligned}\int_{\Gamma_{e}}\tau\delta p{\bf n}\cdot\nabla pdS &
!   =\delta p_{I}\left(\int_{\Gamma_{e}}\tau N^{I}{\bf n}\cdot\nabla N^{J}
!   dS\right)p_{J}\end{aligned}
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix21_test_1.F90)
!
! See also: [[FacetMatrix21_1]], [[FacetMatrix21_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix21_3( elemsd, tauvar ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet, including the normal
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, defined on the facet
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix, shape `(nns, nns)`
END FUNCTION FacetMatrix21_3
END INTERFACE

INTERFACE FacetMatrix21
  MODULE PROCEDURE FacetMatrix21_3
END INTERFACE FacetMatrix21
