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

PUBLIC :: FacetMatrix12

!----------------------------------------------------------------------------
!                                                              FacetMatrix12
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative of the shape
!   functions.
!
! Builds the element matrix for the product of the normal derivative of
! the shape functions with itself, integrated over the facet.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix with one row and column per node.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}\frac{\partial\delta{\bf \bar{v}}}{\partial{\bf x}}
!   \cdot{\bf n}\cdot\frac{\partial\delta{\bf \bar{v}}}{\partial{\bf x}}
!   \cdot{\bf n}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix12_test_1.F90)
!
! See also: [[FacetMatrix12_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix12_1( elemsd, nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns, nns) without `nCopy`
END FUNCTION FacetMatrix12_1
END INTERFACE

INTERFACE FacetMatrix12
  MODULE PROCEDURE FacetMatrix12_1
END INTERFACE FacetMatrix12

!----------------------------------------------------------------------------
!                                                              FacetMatrix12
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative of the shape
!   functions, scaled by a constant viscosity.
!
! Builds the element matrix for the product of the normal derivative of
! the shape functions with itself, integrated over the facet.
! The result is scaled by `mu * mu`.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix with one row and column per node.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}\mu^2\frac{\partial\delta{\bf \bar{v}}}{\partial{\bf x}}
!   \cdot{\bf n}\cdot\frac{\partial\delta{\bf \bar{v}}}{\partial{\bf x}}
!   \cdot{\bf n}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix12_test_1.F90)
!
! See also: [[FacetMatrix12_1]], [[FacetMatrix12_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix12_2( elemsd, mu, nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! constant viscosity
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns, nns) without `nCopy`
END FUNCTION FacetMatrix12_2
END INTERFACE

INTERFACE FacetMatrix12
  MODULE PROCEDURE FacetMatrix12_2
END INTERFACE FacetMatrix12

!----------------------------------------------------------------------------
!                                                              FacetMatrix12
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative of the shape
!   functions, scaled by a constant viscosity and a parameter `tau`.
!
! Builds the element matrix for the product of the normal derivative of
! the shape functions with itself, integrated over the facet.
! The result is scaled by `tau * mu * mu`.
! The parameter `tau` is a `FEVariable_` interpolated at the quadrature
! points.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix with one row and column per node.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}\tau\mu^2\frac{\partial\delta{\bf \bar{v}}}
!   {\partial{\bf x}}\cdot{\bf n}\cdot\frac{\partial\delta{\bf \bar{v}}}
!   {\partial{\bf x}}\cdot{\bf n}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix12_test_1.F90)
!
! See also: [[FacetMatrix12_2]], [[FacetMatrix12_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix12_3( elemsd, mu, tauvar, nCopy ) &
  & RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! constant viscosity
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! parameter `tau`
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns, nns) without `nCopy`
END FUNCTION FacetMatrix12_3
END INTERFACE

INTERFACE FacetMatrix12
  MODULE PROCEDURE FacetMatrix12_3
END INTERFACE FacetMatrix12

!----------------------------------------------------------------------------
!                                                              FacetMatrix12
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative of the shape
!   functions, scaled by a variable viscosity.
!
! Builds the element matrix for the product of the normal derivative of
! the shape functions with itself, integrated over the facet.
! The viscosity `mu` is a `FEVariable_` interpolated at the quadrature
! points.
! The result is scaled by `mu * mu` at each quadrature point.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix with one row and column per node.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}\mu^2\frac{\partial\delta{\bf \bar{v}}}{\partial{\bf x}}
!   \cdot{\bf n}\cdot\frac{\partial\delta{\bf \bar{v}}}{\partial{\bf x}}
!   \cdot{\bf n}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix12_test_1.F90)
!
! See also: [[FacetMatrix12_2]], [[FacetMatrix12_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix12_4( elemsd, mu, nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! viscosity
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns, nns) without `nCopy`
END FUNCTION FacetMatrix12_4
END INTERFACE

INTERFACE FacetMatrix12
  MODULE PROCEDURE FacetMatrix12_4
END INTERFACE FacetMatrix12

!----------------------------------------------------------------------------
!                                                              FacetMatrix12
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative of the shape
!   functions, scaled by a variable viscosity and a parameter `tau`.
!
! Builds the element matrix for the product of the normal derivative of
! the shape functions with itself, integrated over the facet.
! The viscosity `mu` and the parameter `tau` are `FEVariable_` objects.
! Both are interpolated at the quadrature points.
! The result is scaled by `tau * mu * mu` at each quadrature point.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix with one row and column per node.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}\tau\mu^2\frac{\partial\delta{\bf \bar{v}}}
!   {\partial{\bf x}}\cdot{\bf n}\cdot\frac{\partial\delta{\bf \bar{v}}}
!   {\partial{\bf x}}\cdot{\bf n}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix12_test_1.F90)
!
! See also: [[FacetMatrix12_3]], [[FacetMatrix12_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix12_5( elemsd, mu, tauvar, nCopy ) &
  & RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! viscosity
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! parameter `tau`
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns, nns) without `nCopy`
END FUNCTION FacetMatrix12_5
END INTERFACE

INTERFACE FacetMatrix12
  MODULE PROCEDURE FacetMatrix12_5
END INTERFACE FacetMatrix12
