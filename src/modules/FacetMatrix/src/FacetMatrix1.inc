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

PUBLIC :: FacetMatrix1

!----------------------------------------------------------------------------
!                                                              FacetMatrix1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction jump for VMS-FEM for CFD,
!   with `mu = 1` and `tau = 1`.
!
! Returns the element matrix of the viscous traction jump term on the
! facet shared by a master and a slave element.
! The matrix couples the nodes of both elements.
!
! The facet integral is a sum over the quadrature points of the master
! element. Master point `ips` matches slave point `quadMap(ips)`.
! The weight of each point is `js * ws * thickness` of the master element.
!
! @note
! This variant uses `mu = 1` and `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * (nns1 + nns2)`.
!   Here `nns1` and `nns2` are the numbers of nodal shape functions of
!   the master and slave elements, and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e}
!   \left[\!\left[ 2{\bf d}(\delta{\bf v})\cdot{\bf n}\right]\!\right]
!   \cdot
!   \left[\!\left[ 2{\bf d}({\bf v})\cdot{\bf n}\right]\!\right] dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix1_test_1.F90)
!
! See also: [[FacetMatrix1_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix1_1( masterElemSD, slaveElemSD, &
  & quadMap ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix1_1
END INTERFACE

INTERFACE FacetMatrix1
  MODULE PROCEDURE FacetMatrix1_1
END INTERFACE FacetMatrix1

!----------------------------------------------------------------------------
!                                                              FacetMatrix1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction jump for VMS-FEM for CFD,
!   with constant viscosities and `tau = 1`.
!
! Returns the element matrix of the viscous traction jump term on the
! facet shared by a master and a slave element.
! The matrix couples the nodes of both elements.
!
! The viscosity is constant in each element. `muMaster` scales the master
! traction and `muSlave` scales the slave traction.
!
! The facet integral is a sum over the quadrature points of the master
! element. Master point `ips` matches slave point `quadMap(ips)`.
! The weight of each point is `js * ws * thickness` of the master element.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * (nns1 + nns2)`.
!   Here `nns1` and `nns2` are the numbers of nodal shape functions of
!   the master and slave elements, and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e}
!   \left[\!\left[ 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right]\!\right]
!   \cdot
!   \left[\!\left[ 2\mu{\bf d}({\bf v})\cdot{\bf n}\right]\!\right] dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix1_test_1.F90)
!
! See also: [[FacetMatrix1_1]], [[FacetMatrix1_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix1_2( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix1_2
END INTERFACE

INTERFACE FacetMatrix1
  MODULE PROCEDURE FacetMatrix1_2
END INTERFACE FacetMatrix1

!----------------------------------------------------------------------------
!                                                              FacetMatrix1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction jump for VMS-FEM for CFD,
!   with constant viscosities and a variable `tau`.
!
! Returns the element matrix of the viscous traction jump term on the
! facet shared by a master and a slave element.
! The matrix couples the nodes of both elements.
!
! The viscosity is constant in each element. `muMaster` scales the master
! traction and `muSlave` scales the slave traction.
!
! The facet integral is a sum over the quadrature points of the master
! element. Master point `ips` matches slave point `quadMap(ips)`.
! The weight of each point is `js * ws * thickness * tau` of the master
! element. The code interpolates `tauvar` at the master points.
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * (nns1 + nns2)`.
!   Here `nns1` and `nns2` are the numbers of nodal shape functions of
!   the master and slave elements, and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e} \tau
!   \left[\!\left[ 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right]\!\right]
!   \cdot
!   \left[\!\left[ 2\mu{\bf d}({\bf v})\cdot{\bf n}\right]\!\right] dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix1_test_1.F90)
!
! See also: [[FacetMatrix1_2]], [[FacetMatrix1_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix1_3( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauvar, quadMap ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  REAL( DFP ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  REAL( DFP ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, defined on the master element
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix1_3
END INTERFACE

INTERFACE FacetMatrix1
  MODULE PROCEDURE FacetMatrix1_3
END INTERFACE FacetMatrix1

!----------------------------------------------------------------------------
!                                                              FacetMatrix1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction jump for VMS-FEM for CFD,
!   with variable viscosities and `tau = 1`.
!
! Returns the element matrix of the viscous traction jump term on the
! facet shared by a master and a slave element.
! The matrix couples the nodes of both elements.
!
! The viscosity can vary in space. The code interpolates `muMaster` at
! the master points and `muSlave` at the slave points.
!
! The facet integral is a sum over the quadrature points of the master
! element. Master point `ips` matches slave point `quadMap(ips)`.
! The weight of each point is `js * ws * thickness` of the master element.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * (nns1 + nns2)`.
!   Here `nns1` and `nns2` are the numbers of nodal shape functions of
!   the master and slave elements, and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e}
!   \left[\!\left[ 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right]\!\right]
!   \cdot
!   \left[\!\left[ 2\mu{\bf d}({\bf v})\cdot{\bf n}\right]\!\right] dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix1_test_1.F90)
!
! See also: [[FacetMatrix1_2]], [[FacetMatrix1_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix1_4( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, quadMap ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix1_4
END INTERFACE

INTERFACE FacetMatrix1
  MODULE PROCEDURE FacetMatrix1_4
END INTERFACE FacetMatrix1

!----------------------------------------------------------------------------
!                                                              FacetMatrix1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction jump for VMS-FEM for CFD,
!   with variable viscosities and a variable `tau`.
!
! Returns the element matrix of the viscous traction jump term on the
! facet shared by a master and a slave element.
! The matrix couples the nodes of both elements.
!
! The viscosity and `tau` can vary in space. The code interpolates
! `muMaster` and `tauvar` at the master points. It interpolates
! `muSlave` at the slave points.
!
! The facet integral is a sum over the quadrature points of the master
! element. Master point `ips` matches slave point `quadMap(ips)`.
! The weight of each point is `js * ws * thickness * tau` of the master
! element.
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * (nns1 + nns2)`.
!   Here `nns1` and `nns2` are the numbers of nodal shape functions of
!   the master and slave elements, and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e} \tau
!   \left[\!\left[ 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right]\!\right]
!   \cdot
!   \left[\!\left[ 2\mu{\bf d}({\bf v})\cdot{\bf n}\right]\!\right] dS $$
!
! Examples
!
! - [test 1](|base|FacetMatrix/examples/FacetMatrix1_test_1.F90)
!
! See also: [[FacetMatrix1_3]], [[FacetMatrix1_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix1_5( masterElemSD, slaveElemSD, &
  & muMaster, muSlave, tauvar, quadMap ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: masterElemSD
  !! shape data of the master element on the facet
  CLASS( ElemshapeData_ ), INTENT( IN ) :: slaveElemSD
  !! shape data of the slave element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: muMaster
  !! viscosity of the master element
  TYPE( FEVariable_ ), INTENT( IN ) :: muSlave
  !! viscosity of the slave element
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`, defined on the master element
  INTEGER( I4B ), INTENT( IN ) :: quadMap( : )
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix1_5
END INTERFACE

INTERFACE FacetMatrix1
  MODULE PROCEDURE FacetMatrix1_5
END INTERFACE FacetMatrix1
