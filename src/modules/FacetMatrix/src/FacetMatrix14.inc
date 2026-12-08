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

PUBLIC :: FacetMatrix14

!----------------------------------------------------------------------------
!                                                              FacetMatrix14
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the shape functions with
!   the normal derivative of the trial function.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal component of the pressure test function
! with the normal derivative of the velocity.
! The integral runs over the facet.
! This is the transpose of [[FacetMatrix13_1]], with `opt` swapped.
! This version uses the weight `c = 1`.
!
! Let `nns` be the number of nodes and `nsd` the number of space
! dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th component of the normal.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th component of the normal.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} c\,N^{I}\,
!   \frac{\partial N^{J}}{\partial x_{p}}n_{p}\,n_{i}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix14_test_1.F90)
!
! See also: [[FacetMatrix13_1]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix14_1( elemsd, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
END FUNCTION FacetMatrix14_1
END INTERFACE

INTERFACE FacetMatrix14
  MODULE PROCEDURE FacetMatrix14_1
END INTERFACE FacetMatrix14

!----------------------------------------------------------------------------
!                                                              FacetMatrix14
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the shape functions with
!   the normal derivative of the trial function, scaled by a constant.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal component of the pressure test function
! with the normal derivative of the velocity.
! The integral runs over the facet.
! This is the transpose of [[FacetMatrix13_2]], with `opt` swapped.
! This version uses the weight `c = mu`, a constant viscosity.
!
! Let `nns` be the number of nodes and `nsd` the number of space
! dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th component of the normal.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th component of the normal.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,N^{I}\,
!   \frac{\partial N^{J}}{\partial x_{p}}n_{p}\,n_{i}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix14_test_1.F90)
!
! See also: [[FacetMatrix13_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix14_2( elemsd, mu, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! constant viscosity
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
END FUNCTION FacetMatrix14_2
END INTERFACE

INTERFACE FacetMatrix14
  MODULE PROCEDURE FacetMatrix14_2
END INTERFACE FacetMatrix14

!----------------------------------------------------------------------------
!                                                              FacetMatrix14
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the shape functions with
!   the normal derivative of the trial function, scaled by a constant and a
!   variable.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal component of the pressure test function
! with the normal derivative of the velocity.
! The integral runs over the facet.
! This is the transpose of [[FacetMatrix13_3]], with `opt` swapped.
! This version uses the weight `c = mu * tau`.
! Here `mu` is a constant viscosity.
! The stabilization parameter `tau` is given by `tauvar`.
!
! Let `nns` be the number of nodes and `nsd` the number of space
! dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th component of the normal.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th component of the normal.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\tau\,N^{I}\,
!   \frac{\partial N^{J}}{\partial x_{p}}n_{p}\,n_{i}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix14_test_1.F90)
!
! See also: [[FacetMatrix13_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix14_3( elemsd, mu, tauvar, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! constant viscosity
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, interpolated at the integration points
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
END FUNCTION FacetMatrix14_3
END INTERFACE

INTERFACE FacetMatrix14
  MODULE PROCEDURE FacetMatrix14_3
END INTERFACE FacetMatrix14

!----------------------------------------------------------------------------
!                                                              FacetMatrix14
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the shape functions with
!   the normal derivative of the trial function, scaled by a variable.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal component of the pressure test function
! with the normal derivative of the velocity.
! The integral runs over the facet.
! This is the transpose of [[FacetMatrix13_4]], with `opt` swapped.
! This version uses the weight `c = mu`.
! Here `mu` is a viscosity that varies over the facet.
!
! Let `nns` be the number of nodes and `nsd` the number of space
! dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th component of the normal.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th component of the normal.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,N^{I}\,
!   \frac{\partial N^{J}}{\partial x_{p}}n_{p}\,n_{i}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix14_test_1.F90)
!
! See also: [[FacetMatrix13_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix14_4( elemsd, mu, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! viscosity, interpolated at the integration points
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix14_4
END INTERFACE

INTERFACE FacetMatrix14
  MODULE PROCEDURE FacetMatrix14_4
END INTERFACE FacetMatrix14

!----------------------------------------------------------------------------
!                                                              FacetMatrix14
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the shape functions with
!   the normal derivative of the trial function, scaled by two variables.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal component of the pressure test function
! with the normal derivative of the velocity.
! The integral runs over the facet.
! This is the transpose of [[FacetMatrix13_5]], with `opt` swapped.
! This version uses the weight `c = mu * tau`.
! Here `mu` is a viscosity that varies over the facet.
! The stabilization parameter `tau` is given by `tauvar`.
!
! Let `nns` be the number of nodes and `nsd` the number of space
! dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th component of the normal.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th component of the normal.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\tau\,N^{I}\,
!   \frac{\partial N^{J}}{\partial x_{p}}n_{p}\,n_{i}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix14_test_1.F90)
!
! See also: [[FacetMatrix13_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix14_5( elemsd, mu, tauvar, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! viscosity, interpolated at the integration points
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, interpolated at the integration points
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix14_5
END INTERFACE

INTERFACE FacetMatrix14
  MODULE PROCEDURE FacetMatrix14_5
END INTERFACE FacetMatrix14
