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

PUBLIC :: FacetMatrix15

!----------------------------------------------------------------------------
!                                                              FacetMatrix15
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative jump term
!   across an interface, for VMS-FEM for CFD.
!
! Builds the element matrix of an interface term in VMS-FEM for CFD.
! The interface is the facet shared by a master and a slave element.
! The term couples the normal derivative of shape function `I` with the
! average gradient of shape function `J`. Each side uses its own normal.
! The rows and columns run over the master nodes first, then the slave
! nodes.
! This version uses `mu = 1` and `tau = 1`.
!
! The integral uses the quadrature points of the master facet.
! The point `quadMap(ips)` of the slave facet matches the point `ips`
! of the master facet.
!
! Let `nns` be the total number of nodes of both elements and `nsd` the
! number of space dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th gradient component.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th gradient component.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,
!   \left({\bf n}\cdot\nabla N^{I}\right)\tau\,\frac{1}{2}
!   \frac{\partial N^{J}}{\partial x_{i}}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix15_test_1.F90)
!
! See also: [[FacetMatrix15_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix15_1( masterElemSD, slaveElemSD, &
  & quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix15_1
END INTERFACE

INTERFACE FacetMatrix15
  MODULE PROCEDURE FacetMatrix15_1
END INTERFACE FacetMatrix15

!----------------------------------------------------------------------------
!                                                              FacetMatrix15
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative jump term
!   with a constant viscosity on each side.
!
! Builds the element matrix of an interface term in VMS-FEM for CFD.
! The interface is the facet shared by a master and a slave element.
! The term couples the normal derivative of shape function `I` with the
! average gradient of shape function `J`. Each side uses its own normal.
! The rows and columns run over the master nodes first, then the slave
! nodes.
! This version uses constant `mu` on each side and `tau = 1`.
!
! The integral uses the quadrature points of the master facet.
! The point `quadMap(ips)` of the slave facet matches the point `ips`
! of the master facet.
!
! Let `nns` be the total number of nodes of both elements and `nsd` the
! number of space dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th gradient component.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th gradient component.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,
!   \left({\bf n}\cdot\nabla N^{I}\right)\tau\,\frac{1}{2}
!   \frac{\partial N^{J}}{\partial x_{i}}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix15_test_1.F90)
!
! See also: [[FacetMatrix15_1]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix15_2( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity `mu` of the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity `mu` of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix15_2
END INTERFACE

INTERFACE FacetMatrix15
  MODULE PROCEDURE FacetMatrix15_2
END INTERFACE FacetMatrix15

!----------------------------------------------------------------------------
!                                                              FacetMatrix15
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative jump term
!   with constant viscosity and stabilisation parameters.
!
! Builds the element matrix of an interface term in VMS-FEM for CFD.
! The interface is the facet shared by a master and a slave element.
! The term couples the normal derivative of shape function `I` with the
! average gradient of shape function `J`. Each side uses its own normal.
! The rows and columns run over the master nodes first, then the slave
! nodes.
! This version uses constant `mu` and constant `tau` on each side.
!
! The integral uses the quadrature points of the master facet.
! The point `quadMap(ips)` of the slave facet matches the point `ips`
! of the master facet.
!
! Let `nns` be the total number of nodes of both elements and `nsd` the
! number of space dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th gradient component.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th gradient component.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,
!   \left({\bf n}\cdot\nabla N^{I}\right)\tau\,\frac{1}{2}
!   \frac{\partial N^{J}}{\partial x_{i}}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix15_test_1.F90)
!
! See also: [[FacetMatrix15_1]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix15_3( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauMaster, tauSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity `mu` of the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity `mu` of the slave element
  REAL( DFP ), INTENT( IN ) :: tauMaster
  !! stabilisation parameter `tau` of the master element
  REAL( DFP ), INTENT( IN ) :: tauSlave
  !! stabilisation parameter `tau` of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix15_3
END INTERFACE

INTERFACE FacetMatrix15
  MODULE PROCEDURE FacetMatrix15_3
END INTERFACE FacetMatrix15

!----------------------------------------------------------------------------
!                                                              FacetMatrix15
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative jump term
!   with a viscosity given as a finite element variable.
!
! Builds the element matrix of an interface term in VMS-FEM for CFD.
! The interface is the facet shared by a master and a slave element.
! The term couples the normal derivative of shape function `I` with the
! average gradient of shape function `J`. Each side uses its own normal.
! The rows and columns run over the master nodes first, then the slave
! nodes.
! This version takes `mu` as `FEVariable_` and uses `tau = 1`.
! It interpolates `mu` at the quadrature points of each side.
!
! The integral uses the quadrature points of the master facet.
! The point `quadMap(ips)` of the slave facet matches the point `ips`
! of the master facet.
!
! Let `nns` be the total number of nodes of both elements and `nsd` the
! number of space dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th gradient component.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th gradient component.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,
!   \left({\bf n}\cdot\nabla N^{I}\right)\tau\,\frac{1}{2}
!   \frac{\partial N^{J}}{\partial x_{i}}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix15_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix15_test_2.F90)
!
! See also: [[FacetMatrix15_1]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix15_4( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity `mu` of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity `mu` of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix15_4
END INTERFACE

INTERFACE FacetMatrix15
  MODULE PROCEDURE FacetMatrix15_4
END INTERFACE FacetMatrix15

!----------------------------------------------------------------------------
!                                                              FacetMatrix15
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative jump term
!   with a stabilisation parameter given as a finite element variable.
!
! Builds the element matrix of an interface term in VMS-FEM for CFD.
! The interface is the facet shared by a master and a slave element.
! The term couples the normal derivative of shape function `I` with the
! average gradient of shape function `J`. Each side uses its own normal.
! The rows and columns run over the master nodes first, then the slave
! nodes.
! This version uses constant `mu` and takes `tau` as `FEVariable_`.
! It interpolates `tau` at the quadrature points of each side.
!
! The integral uses the quadrature points of the master facet.
! The point `quadMap(ips)` of the slave facet matches the point `ips`
! of the master facet.
!
! Let `nns` be the total number of nodes of both elements and `nsd` the
! number of space dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th gradient component.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th gradient component.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,
!   \left({\bf n}\cdot\nabla N^{I}\right)\tau\,\frac{1}{2}
!   \frac{\partial N^{J}}{\partial x_{i}}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix15_test_1.F90)
!
! See also: [[FacetMatrix15_1]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix15_5( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauMaster, tauSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity `mu` of the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity `mu` of the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauMaster
  !! stabilisation parameter `tau` of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauSlave
  !! stabilisation parameter `tau` of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix15_5
END INTERFACE

INTERFACE FacetMatrix15
  MODULE PROCEDURE FacetMatrix15_5
END INTERFACE FacetMatrix15

!----------------------------------------------------------------------------
!                                                              FacetMatrix15
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix of the normal derivative jump term
!   with viscosity and stabilisation given as finite element variables.
!
! Builds the element matrix of an interface term in VMS-FEM for CFD.
! The interface is the facet shared by a master and a slave element.
! The term couples the normal derivative of shape function `I` with the
! average gradient of shape function `J`. Each side uses its own normal.
! The rows and columns run over the master nodes first, then the slave
! nodes.
! This version takes `mu` and `tau` as `FEVariable_`.
! It interpolates both at the quadrature points of each side.
!
! The integral uses the quadrature points of the master facet.
! The point `quadMap(ips)` of the slave facet matches the point `ips`
! of the master facet.
!
! Let `nns` be the total number of nodes of both elements and `nsd` the
! number of space dimensions. The shape of the result depends on `opt`:
!
! 1. If `opt` is 1, the shape is `(nsd * nns, nns)`.
!    Row block `i` holds the `i`-th gradient component.
! 2. For any other `opt`, the shape is `(nns, nsd * nns)`.
!    Column block `j` holds the `j`-th gradient component.
!
! Formula:
!   $$
!   A^{iIJ} = \int_{\Gamma_{e}} \mu\,
!   \left({\bf n}\cdot\nabla N^{I}\right)\tau\,\frac{1}{2}
!   \frac{\partial N^{J}}{\partial x_{i}}\,dS
!   $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix15_test_1.F90)
! - [test 2](|base|FacetMatrix/examples/FacetMatrix15_test_2.F90)
!
! See also: [[FacetMatrix15_1]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix15_6( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauMaster, tauSlave, quadMap, opt ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity `mu` of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity `mu` of the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauMaster
  !! stabilisation parameter `tau` of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauSlave
  !! stabilisation parameter `tau` of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
  INTEGER( I4B ), INTENT( IN ) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix, see the shapes in the description
END FUNCTION FacetMatrix15_6
END INTERFACE

INTERFACE FacetMatrix15
  MODULE PROCEDURE FacetMatrix15_6
END INTERFACE FacetMatrix15
