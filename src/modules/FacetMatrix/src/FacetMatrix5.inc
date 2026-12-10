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

PUBLIC :: FacetMatrix5

!----------------------------------------------------------------------------
!                                                              FacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the jump of the strain-rate traction, for
!   VMS-FEM for CFD
!
! Returns the facet matrix that couples the master and slave elements
! of an interior facet.
! The rows hold the jump of the viscous traction of the velocity test
! function. The columns hold half the gradient of the shape functions.
! The nodes of the master element come first, then the slave nodes.
!
! With `opt = 1`, row `(i - 1) * nns + I` is velocity component `i` of
! node `I`, and column `J` is node `J`.
! Here `nns` is the total number of nodes of both elements.
! The value of `opt` sets the layout of the components, see `opt` below.
! The matrix is not square.
!
! @note
! `masterElemSD` and `slaveElemSD` must hold the shape data of the
! same facet, evaluated at the same number of quadrature points.
! `quadMap` links each point of the master to a point of the slave.
! @endnote
!
! Formula:
!   $$
!   K_{iI,J} = \int_{\Gamma_{e}}[[2{\bf d}\left(N^{I}{\bf e}_{i}\right)
!   \cdot{\bf n}]]\cdot\frac{1}{2}\nabla N^{J}dS
!   $$
!
! Here $[[a]] = a^{+} + a^{-}$ adds the master and slave values.
! Each side uses its own outward normal.
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix5_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix5_test_2.F90)
!
! See also: [[FacetMatrix5_2]], [[FacetMatrix5_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix5_1( masterElemSD, slaveElemSD, &
  & quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix
END FUNCTION FacetMatrix5_1
END INTERFACE

INTERFACE FacetMatrix5
  MODULE PROCEDURE FacetMatrix5_1
END INTERFACE FacetMatrix5

!----------------------------------------------------------------------------
!                                                              FacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the jump of the viscous traction with constant
!   viscosities, for VMS-FEM for CFD
!
! Returns the matrix of [[FacetMatrix5_1]] with the viscous traction
! `2 mu d(v) n` in the rows.
!
! The viscosity is constant in each element.
! The matrix layout is the same as in [[FacetMatrix5_1]].
!
! @note
! `masterElemSD` and `slaveElemSD` must hold the shape data of the
! same facet, evaluated at the same number of quadrature points.
! `quadMap` links each point of the master to a point of the slave.
! @endnote
!
! Formula:
!   $$
!   K_{iI,J} = \int_{\Gamma_{e}}[[2\mu{\bf d}\left(N^{I}{\bf e}_{i}\right)
!   \cdot{\bf n}]]\cdot\frac{1}{2}\nabla N^{J}dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix5_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix5_test_2.F90)
! - [test 3](|base|FacetMatrix/examples/FacetMatrix5_test_3.F90)
!
! See also: [[FacetMatrix5_1]], [[FacetMatrix5_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix5_2( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity in the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity in the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix
END FUNCTION FacetMatrix5_2
END INTERFACE

INTERFACE FacetMatrix5
  MODULE PROCEDURE FacetMatrix5_2
END INTERFACE FacetMatrix5

!----------------------------------------------------------------------------
!                                                              FacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of the jump of the viscous traction with
!   constant viscosities and stabilization parameters
!
! Returns the facet matrix of [[FacetMatrix5_2]], weighted by the
! stabilization parameter `tau`.
! The weight multiplies the gradient columns of each element.
! The viscosity and `tau` are constant in each element.
! The matrix layout is the same as in [[FacetMatrix5_1]].
!
! @note
! `masterElemSD` and `slaveElemSD` must hold the shape data of the
! same facet, evaluated at the same number of quadrature points.
! `quadMap` links each point of the master to a point of the slave.
! @endnote
!
! Formula:
!   $$
!   K_{iI,J} = \int_{\Gamma_{e}}[[2\mu{\bf d}\left(N^{I}{\bf e}_{i}\right)
!   \cdot{\bf n}]]\cdot\frac{\tau^{J}}{2}\nabla N^{J}dS
!   $$
!
! Here $\tau^{J}$ is the `tau` of the element that owns node `J`.
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix5_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix5_test_2.F90)
! - [test 3](|base|FacetMatrix/examples/FacetMatrix5_test_3.F90)
!
! See also: [[FacetMatrix5_2]], [[FacetMatrix5_5]], [[FacetMatrix5_6]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix5_3( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauMaster, tauSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity in the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity in the slave element
  REAL( DFP ), INTENT( IN ) :: tauMaster
  !! stabilization parameter in the master element
  REAL( DFP ), INTENT( IN ) :: tauSlave
  !! stabilization parameter in the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix
END FUNCTION FacetMatrix5_3
END INTERFACE

INTERFACE FacetMatrix5
  MODULE PROCEDURE FacetMatrix5_3
END INTERFACE FacetMatrix5

!----------------------------------------------------------------------------
!                                                              FacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the jump of the viscous traction with variable
!   viscosities, for VMS-FEM for CFD
!
! Returns the same matrix as [[FacetMatrix5_2]].
! Here the viscosity is a `FEVariable_` in each element.
! The code interpolates it at the quadrature points of that element.
! The matrix layout is the same as in [[FacetMatrix5_1]].
!
! @note
! `masterElemSD` and `slaveElemSD` must hold the shape data of the
! same facet, evaluated at the same number of quadrature points.
! `quadMap` links each point of the master to a point of the slave.
! @endnote
!
! Formula:
!   $$
!   K_{iI,J} = \int_{\Gamma_{e}}[[2\mu{\bf d}\left(N^{I}{\bf e}_{i}\right)
!   \cdot{\bf n}]]\cdot\frac{1}{2}\nabla N^{J}dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix5_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix5_test_2.F90)
! - [test 3](|base|FacetMatrix/examples/FacetMatrix5_test_3.F90)
!
! See also: [[FacetMatrix5_2]], [[FacetMatrix5_6]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix5_4( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity in the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity in the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix
END FUNCTION FacetMatrix5_4
END INTERFACE

INTERFACE FacetMatrix5
  MODULE PROCEDURE FacetMatrix5_4
END INTERFACE FacetMatrix5

!----------------------------------------------------------------------------
!                                                              FacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of the jump of the viscous traction with
!   constant viscosities and variable stabilization parameters
!
! Returns the same matrix as [[FacetMatrix5_3]].
! Here `tau` is a `FEVariable_` in each element.
! The code interpolates it at the quadrature points of that element.
! The viscosity is constant in each element.
! The matrix layout is the same as in [[FacetMatrix5_1]].
!
! @note
! `masterElemSD` and `slaveElemSD` must hold the shape data of the
! same facet, evaluated at the same number of quadrature points.
! `quadMap` links each point of the master to a point of the slave.
! @endnote
!
! Formula:
!   $$
!   K_{iI,J} = \int_{\Gamma_{e}}[[2\mu{\bf d}\left(N^{I}{\bf e}_{i}\right)
!   \cdot{\bf n}]]\cdot\frac{\tau^{J}}{2}\nabla N^{J}dS
!   $$
!
! Here $\tau^{J}$ is the `tau` of the element that owns node `J`.
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix5_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix5_test_2.F90)
! - [test 3](|base|FacetMatrix/examples/FacetMatrix5_test_3.F90)
!
! See also: [[FacetMatrix5_3]], [[FacetMatrix5_6]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix5_5( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauMaster, tauSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity in the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity in the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauMaster
  !! stabilization parameter in the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauSlave
  !! stabilization parameter in the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix
END FUNCTION FacetMatrix5_5
END INTERFACE

INTERFACE FacetMatrix5
  MODULE PROCEDURE FacetMatrix5_5
END INTERFACE FacetMatrix5

!----------------------------------------------------------------------------
!                                                              FacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of the jump of the viscous traction with
!   variable viscosities and stabilization parameters
!
! Returns the same matrix as [[FacetMatrix5_3]].
! Here the viscosity and `tau` are `FEVariable_` objects in each element.
! The code interpolates them at the quadrature points of that element.
! The matrix layout is the same as in [[FacetMatrix5_1]].
!
! @note
! `masterElemSD` and `slaveElemSD` must hold the shape data of the
! same facet, evaluated at the same number of quadrature points.
! `quadMap` links each point of the master to a point of the slave.
! @endnote
!
! Formula:
!   $$
!   K_{iI,J} = \int_{\Gamma_{e}}[[2\mu{\bf d}\left(N^{I}{\bf e}_{i}\right)
!   \cdot{\bf n}]]\cdot\frac{\tau^{J}}{2}\nabla N^{J}dS
!   $$
!
! Here $\tau^{J}$ is the `tau` of the element that owns node `J`.
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix5_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix5_test_2.F90)
! - [test 3](|base|FacetMatrix/examples/FacetMatrix5_test_3.F90)
!
! See also: [[FacetMatrix5_3]], [[FacetMatrix5_4]], [[FacetMatrix5_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix5_6( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauMaster, tauSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity in the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity in the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauMaster
  !! stabilization parameter in the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauSlave
  !! stabilization parameter in the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! the facet matrix
END FUNCTION FacetMatrix5_6
END INTERFACE

INTERFACE FacetMatrix5
  MODULE PROCEDURE FacetMatrix5_6
END INTERFACE FacetMatrix5
