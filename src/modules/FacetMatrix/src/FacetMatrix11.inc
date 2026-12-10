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

PUBLIC :: FacetMatrix11

!----------------------------------------------------------------------------
!                                                              FacetMatrix11
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the jump matrix of the normal derivative across a facet.
!
! Builds the element matrix for the jump of the normal derivative of the
! shape functions across the facet between two elements.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix.
! Its rows and columns hold the nodes of the master element first, then
! the nodes of the slave element.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! @note
! `quadMap(i)` is the index of the slave quadrature point that
! coincides with master quadrature point `i`.
! @endnote
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}[[\frac{\partial N^{I}}{\partial n}]]
!   [[\frac{\partial N^{J}}{\partial n}]]dS
!   $$
!
! Here $[[a]] = a^{+} + a^{-}$ adds the master and slave values.
! Each side uses its own outward normal.
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix11_test_1.F90)
!
! See also: [[FacetMatrix11_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix11_1( masterElemSD, slaveElemSD, quadMap, &
  & nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! slave quadrature point for each master quadrature point
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
END FUNCTION FacetMatrix11_1
END INTERFACE

INTERFACE FacetMatrix11
  MODULE PROCEDURE FacetMatrix11_1
END INTERFACE FacetMatrix11

!----------------------------------------------------------------------------
!                                                              FacetMatrix11
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the jump matrix of mu times the normal derivative
!   across a facet, with constant viscosities.
!
! Builds the element matrix for the jump of `mu * dN/dn` across
! the facet between two elements.
! The viscosity is constant on each element.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix.
! Its rows and columns hold the nodes of the master element first, then
! the nodes of the slave element.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! @note
! `quadMap(i)` is the index of the slave quadrature point that
! coincides with master quadrature point `i`.
! @endnote
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}[[\mu\frac{\partial N^{I}}{\partial n}]]
!   [[\mu\frac{\partial N^{J}}{\partial n}]]dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix11_test_1.F90)
!
! See also: [[FacetMatrix11_1]], [[FacetMatrix11_3]], [[FacetMatrix11_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix11_2( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap, nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! slave quadrature point for each master quadrature point
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
END FUNCTION FacetMatrix11_2
END INTERFACE

INTERFACE FacetMatrix11
  MODULE PROCEDURE FacetMatrix11_2
END INTERFACE FacetMatrix11

!----------------------------------------------------------------------------
!                                                              FacetMatrix11
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the weighted jump matrix of mu times the normal
!   derivative across a facet, with constant viscosities.
!
! Builds the element matrix for the jump of `mu * dN/dn` across
! the facet between two elements, weighted by the stabilization
! parameter `tau`.
! The viscosity is constant on each element.
! The parameter `tau` is a `FEVariable_` interpolated at the master
! quadrature points.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix.
! Its rows and columns hold the nodes of the master element first, then
! the nodes of the slave element.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! @note
! `quadMap(i)` is the index of the slave quadrature point that
! coincides with master quadrature point `i`.
! @endnote
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}\tau[[\mu\frac{\partial N^{I}}{\partial n}]]
!   [[\mu\frac{\partial N^{J}}{\partial n}]]dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix11_test_1.F90)
!
! See also: [[FacetMatrix11_2]], [[FacetMatrix11_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix11_3( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauvar, quadMap, nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! slave quadrature point for each master quadrature point
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
END FUNCTION FacetMatrix11_3
END INTERFACE

INTERFACE FacetMatrix11
  MODULE PROCEDURE FacetMatrix11_3
END INTERFACE FacetMatrix11

!----------------------------------------------------------------------------
!                                                              FacetMatrix11
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the jump matrix of mu times the normal derivative
!   across a facet, with variable viscosities.
!
! Builds the element matrix for the jump of `mu * dN/dn` across
! the facet between two elements.
! The viscosity of each element is a `FEVariable_`.
! It is interpolated at the quadrature points of that element.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix.
! Its rows and columns hold the nodes of the master element first, then
! the nodes of the slave element.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! @note
! `quadMap(i)` is the index of the slave quadrature point that
! coincides with master quadrature point `i`.
! @endnote
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}[[\mu\frac{\partial N^{I}}{\partial n}]]
!   [[\mu\frac{\partial N^{J}}{\partial n}]]dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix11_test_1.F90)
! - [test 3](|base|FacetMatrix/examples/FacetMatrix11_test_3.F90)
!
! See also: [[FacetMatrix11_2]], [[FacetMatrix11_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix11_4( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap, nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! slave quadrature point for each master quadrature point
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
END FUNCTION FacetMatrix11_4
END INTERFACE

INTERFACE FacetMatrix11
  MODULE PROCEDURE FacetMatrix11_4
END INTERFACE FacetMatrix11

!----------------------------------------------------------------------------
!                                                              FacetMatrix11
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the weighted jump matrix of mu times the normal
!   derivative across a facet, with variable viscosities.
!
! Builds the element matrix for the jump of `mu * dN/dn` across
! the facet between two elements, weighted by the stabilization
! parameter `tau`.
! The viscosity of each element and `tau` are `FEVariable_` objects.
! Each is interpolated at the quadrature points of its element.
! This term is used in VMS-FEM for CFD.
!
! The result is a square matrix.
! Its rows and columns hold the nodes of the master element first, then
! the nodes of the slave element.
! If `nCopy` is present, the matrix is repeated `nCopy` times along the
! diagonal. Use it for vector-valued problems.
!
! @note
! `quadMap(i)` is the index of the slave quadrature point that
! coincides with master quadrature point `i`.
! @endnote
!
! Formula:
!   $$
!   \int_{\Gamma_{e}}\tau[[\mu\frac{\partial N^{I}}{\partial n}]]
!   [[\mu\frac{\partial N^{J}}{\partial n}]]dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix11_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix11_test_2.F90)
! - [test 3](|base|FacetMatrix/examples/FacetMatrix11_test_3.F90)
!
! See also: [[FacetMatrix11_3]], [[FacetMatrix11_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix11_5( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauvar, quadMap, nCopy ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! slave quadrature point for each master quadrature point
  INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: nCopy
  !! number of diagonal copies of the matrix
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
END FUNCTION FacetMatrix11_5
END INTERFACE

INTERFACE FacetMatrix11
  MODULE PROCEDURE FacetMatrix11_5
END INTERFACE FacetMatrix11
