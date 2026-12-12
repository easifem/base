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

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet (interface) matrices for VMS-FEM for CFD.
!
! This module contains the element matrices of the terms that live on a
! facet. Some families couple a master and a slave element that share
! the facet. The others use one element only.
!
! Notation:
!
! - The facet integral is a sum over the quadrature points of the master
!   element. The weight of a point is `js * ws * thickness` of the master
!   element. Master point `ips` matches slave point `quadMap(ips)`.
! - $N^I$ are the shape functions. $I, J$ are node numbers and $i, j, a$
!   are space directions.
! - $\partial_n N^I = \nabla N^I \cdot \mathbf{n}$ is the normal
!   derivative. `GetProjectionOfdNdXt` computes it.
! - Each element uses its own outward normal, so $\mathbf{n}^- =
!   -\mathbf{n}^+$ on the slave side.
! - The jump is $[\![ a ]\!] = a^+(\mathbf{n}^+) + a^-(\mathbf{n}^-)$.
!   The average is $\{ b \} = \frac{1}{2}(b^+ + b^-)$.
! - $\mathbf{d}(\mathbf{u}) = \frac{1}{2}(\nabla \mathbf{u} +
!   \nabla \mathbf{u}^T)$ is the strain rate.
!
! The viscous traction of one vector shape function is
!
! $$ [2 \mathbf{d}(N^I \mathbf{e}_i) \cdot \mathbf{n}]_a =
!   \delta_{ai} \partial_n N^I + n_i \frac{\partial N^I}{\partial x_a} $$
!
! Velocity-velocity families:
!
! - `CFDFacetMatrix1`, master and slave:
!   $$ K_{iI,jJ} = \int_{\Gamma_e} \tau
!   [\![ 2\mu \mathbf{d}(N^I \mathbf{e}_i) \cdot \mathbf{n} ]\!] \cdot
!   [\![ 2\mu \mathbf{d}(N^J \mathbf{e}_j) \cdot \mathbf{n} ]\!] dS $$
! - `CFDFacetMatrix2`, one element:
!   $$ K_{iI,jJ} = \int_{\Gamma_e} \tau
!   (2\mu \mathbf{d}(N^I \mathbf{e}_i) \cdot \mathbf{n}) \cdot
!   (2\mu \mathbf{d}(N^J \mathbf{e}_j) \cdot \mathbf{n}) dS $$
! - `CFDFacetMatrix11`, master and slave:
!   $$ K_{IJ} = \int_{\Gamma_e} \tau [\![ \mu \partial_n N^I ]\!]
!   [\![ \mu \partial_n N^J ]\!] dS $$
! - `CFDFacetMatrix12`, one element:
!   $$ K_{IJ} = \int_{\Gamma_e} \tau \mu^2 \partial_n N^I
!   \partial_n N^J dS $$
!
! Velocity-pressure families:
!
! - `CFDFacetMatrix3`, one element. It is twice `CFDFacetMatrix13`.
!   $$ K_{iI,J} = \int_{\Gamma_e} \tau \mathbf{n} \cdot
!   (2\mu \mathbf{d}(N^I \mathbf{e}_i) \cdot \mathbf{n}) N^J dS
!   = \int_{\Gamma_e} 2 \tau \mu \partial_n N^I n_i N^J dS $$
! - `CFDFacetMatrix4`, one element, the transpose of `CFDFacetMatrix3`:
!   $$ K_{I,jJ} = \int_{\Gamma_e} 2 \tau \mu N^I n_j \partial_n N^J dS $$
! - `CFDFacetMatrix13`, one element:
!   $$ K_{iI,J} = \int_{\Gamma_e} \tau \mu \partial_n N^I n_i N^J dS $$
! - `CFDFacetMatrix14`, one element, the transpose of `CFDFacetMatrix13`:
!   $$ K_{I,jJ} = \int_{\Gamma_e} \tau \mu N^I n_j \partial_n N^J dS $$
! - `CFDFacetMatrix5`, master and slave:
!   $$ K_{iI,J} = \int_{\Gamma_e}
!   [\![ 2\mu \mathbf{d}(N^I \mathbf{e}_i) \cdot \mathbf{n} ]\!] \cdot
!   \frac{1}{2} \tau \nabla N^J dS $$
!   This is $[\![ 2\mu \mathbf{d}(\delta \mathbf{v}) \cdot \mathbf{n} ]\!]
!   \cdot \{ \tau \nabla p \}$.
! - `CFDFacetMatrix15`, master and slave:
!   $$ K_{iI,J} = \int_{\Gamma_e} [\![ \mu \partial_n N^I ]\!]
!   \frac{1}{2} \tau \frac{\partial N^J}{\partial x_i} dS $$
!   This is $[\![ \mu \partial_n \delta \mathbf{v} ]\!] \cdot
!   \{ \tau \nabla p \}$.
!
! Pressure-pressure families:
!
! - `CFDFacetMatrix21`, one element:
!   $$ K_{IJ} = \int_{\Gamma_e} \tau N^I \partial_n N^J dS $$
! - `CFDFacetMatrix22`, one element, the transpose of `CFDFacetMatrix21`:
!   $$ K_{IJ} = \int_{\Gamma_e} \tau \partial_n N^I N^J dS $$
!
! The numbered variants differ in the coefficients:
!
! - `_1`: $\mu = 1$ and $\tau = 1$.
! - `_2`: constant $\mu$, one value per side in the master and slave
!   families.
! - `_3`: constant $\mu$ and $\tau$.
! - `_4`: $\mu$ varies in space. It is a finite element variable,
!   interpolated at the quadrature points.
! - `_5` and `_6`: $\mu$ and $\tau$, one or both varying in space.
!   `_6` exists only in `CFDFacetMatrix5` and `CFDFacetMatrix15`.
! - `CFDFacetMatrix21` and `CFDFacetMatrix22` have only $\tau$: none in `_1`,
!   constant in `_2` and varying in space in `_3`.
!
! `opt` sets whether the space-direction blocks of the vector families
! run along the rows or the columns. `CFDFacetMatrix11` and `CFDFacetMatrix12`
! take an optional `nCopy`, which repeats the scalar matrix on the
! diagonal once for each velocity component.
!
! Changes:
! - 2026-12-12: The code of the `FacetMatrix*.inc` files is now in this
!   module.
! - 2026-12-12: The formulas in the docblocks of `CFDFacetMatrix3`, `4`,
!   `12`, `13`, `14` and `15` now match the code.

MODULE CFDFacetMatrix_Method
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FEVariable_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: CFDFacetMatrix1
PUBLIC :: CFDFacetMatrix2
PUBLIC :: CFDFacetMatrix3
PUBLIC :: CFDFacetMatrix4
PUBLIC :: CFDFacetMatrix5
PUBLIC :: CFDFacetMatrix11
PUBLIC :: CFDFacetMatrix12
PUBLIC :: CFDFacetMatrix13
PUBLIC :: CFDFacetMatrix14
PUBLIC :: CFDFacetMatrix15
PUBLIC :: CFDFacetMatrix21
PUBLIC :: CFDFacetMatrix22

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix1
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix1_test_1.F90)
!
! See also: [[CFDFacetMatrix1_2]]

INTERFACE CFDFacetMatrix1
  MODULE PURE FUNCTION CFDFacetMatrix1_1(masterElemSD, slaveElemSD, &
                                         quadMap) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix1_1
END INTERFACE CFDFacetMatrix1

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix1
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix1_test_1.F90)
!
! See also: [[CFDFacetMatrix1_1]], [[CFDFacetMatrix1_3]]

INTERFACE CFDFacetMatrix1
  MODULE PURE FUNCTION CFDFacetMatrix1_2(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, quadMap) &
                                         RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity of the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix1_2
END INTERFACE CFDFacetMatrix1

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix1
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix1_test_1.F90)
!
! See also: [[CFDFacetMatrix1_2]], [[CFDFacetMatrix1_5]]

INTERFACE CFDFacetMatrix1
  MODULE PURE FUNCTION CFDFacetMatrix1_3(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, tauvar, quadMap) &
                                         RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity of the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, defined on the master element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix1_3
END INTERFACE CFDFacetMatrix1

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix1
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix1_test_1.F90)
!
! See also: [[CFDFacetMatrix1_2]], [[CFDFacetMatrix1_5]]

INTERFACE CFDFacetMatrix1
  MODULE PURE FUNCTION CFDFacetMatrix1_4(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, quadMap) &
                                         RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity of the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix1_4
END INTERFACE CFDFacetMatrix1

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix1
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix1_test_1.F90)
!
! See also: [[CFDFacetMatrix1_3]], [[CFDFacetMatrix1_4]]

INTERFACE CFDFacetMatrix1
  MODULE PURE FUNCTION CFDFacetMatrix1_5(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, tauvar, quadMap) &
                                         RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity of the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, defined on the master element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave quadrature point that matches master
  !! point `ips`; size is the number of quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix1_5
END INTERFACE CFDFacetMatrix1

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction term for VMS-FEM for CFD,
!   with `mu = 1` and `tau = 1`.
!
! Returns the element matrix of the viscous traction term on a facet
! of one element.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness`.
!
! @note
! This variant uses `mu = 1` and `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * nns`.
!   Here `nns` is the number of nodal shape functions of the element
!   and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e}
!   \left( 2{\bf d}(\delta{\bf v})\cdot{\bf n}\right)\cdot
!   \left( 2{\bf d}({\bf v})\cdot{\bf n}\right) dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix2_test_1.F90)
!
! See also: [[CFDFacetMatrix2_2]]

INTERFACE CFDFacetMatrix2
  MODULE PURE FUNCTION CFDFacetMatrix2_1(elemsd) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix2_1
END INTERFACE CFDFacetMatrix2

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction term for VMS-FEM for CFD,
!   with constant viscosity and `tau = 1`.
!
! Returns the element matrix of the viscous traction term on a facet
! of one element.
!
! The viscosity `mu` is constant. The matrix scales with `mu * mu`.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu * mu`.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * nns`.
!   Here `nns` is the number of nodal shape functions of the element
!   and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e}
!   \left( 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right)\cdot
!   \left( 2\mu{\bf d}({\bf v})\cdot{\bf n}\right) dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix2_test_1.F90)
!
! See also: [[CFDFacetMatrix2_1]], [[CFDFacetMatrix2_3]]

INTERFACE CFDFacetMatrix2
  MODULE PURE FUNCTION CFDFacetMatrix2_2(elemsd, mu) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! viscosity
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix2_2
END INTERFACE CFDFacetMatrix2

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction term for VMS-FEM for CFD,
!   with constant viscosity and a variable `tau`.
!
! Returns the element matrix of the viscous traction term on a facet
! of one element.
!
! The viscosity `mu` is constant. The code interpolates `tauvar` at the
! quadrature points.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * tau * mu * mu`.
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * nns`.
!   Here `nns` is the number of nodal shape functions of the element
!   and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e} \tau
!   \left( 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right)\cdot
!   \left( 2\mu{\bf d}({\bf v})\cdot{\bf n}\right) dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix2_test_1.F90)
!
! See also: [[CFDFacetMatrix2_2]], [[CFDFacetMatrix2_5]]

INTERFACE CFDFacetMatrix2
  MODULE PURE FUNCTION CFDFacetMatrix2_3(elemsd, mu, tauvar) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! viscosity
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix2_3
END INTERFACE CFDFacetMatrix2

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction term for VMS-FEM for CFD,
!   with variable viscosity and `tau = 1`.
!
! Returns the element matrix of the viscous traction term on a facet
! of one element.
!
! The viscosity can vary in space. The code interpolates `mu` at the
! quadrature points.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu * mu`.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * nns`.
!   Here `nns` is the number of nodal shape functions of the element
!   and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e}
!   \left( 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right)\cdot
!   \left( 2\mu{\bf d}({\bf v})\cdot{\bf n}\right) dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix2_test_1.F90)
!
! See also: [[CFDFacetMatrix2_2]], [[CFDFacetMatrix2_5]]

INTERFACE CFDFacetMatrix2
  MODULE PURE FUNCTION CFDFacetMatrix2_4(elemsd, mu) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix2_4
END INTERFACE CFDFacetMatrix2

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction term for VMS-FEM for CFD,
!   with variable viscosity and a variable `tau`.
!
! Returns the element matrix of the viscous traction term on a facet
! of one element.
!
! The viscosity and `tau` can vary in space. The code interpolates `mu`
! and `tauvar` at the quadrature points.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * tau * mu * mu`.
!
! Returns:
!   ans : REAL(DFP) - square matrix of size `nsd * nns`.
!   Here `nns` is the number of nodal shape functions of the element
!   and `nsd` is the spatial dimension.
!
! Formula:
!   $$ \int_{\Gamma_e} \tau
!   \left( 2\mu{\bf d}(\delta{\bf v})\cdot{\bf n}\right)\cdot
!   \left( 2\mu{\bf d}({\bf v})\cdot{\bf n}\right) dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix2_test_1.F90)
!
! See also: [[CFDFacetMatrix2_3]], [[CFDFacetMatrix2_4]]

INTERFACE CFDFacetMatrix2
  MODULE PURE FUNCTION CFDFacetMatrix2_5(elemsd, mu, tauvar) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix2_5
END INTERFACE CFDFacetMatrix2

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix3
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction against a scalar shape
!   function for VMS-FEM for CFD, with `mu = 1` and `tau = 1`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples the viscous traction with a scalar shape function.
!
! Rows come from the gradients of the shape functions.
! Columns come from the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness`.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns1` rows and `nns2` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns1` rows and `nsd * nns2` columns.
!
! @note
! This variant uses `mu = 1` and `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ K_{iI,J} = \int_{\Gamma_e} 2 \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!   It is twice the matrix of [[CFDFacetMatrix13_1]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix3_test_1.F90)
!
! See also: [[CFDFacetMatrix3_2]]

INTERFACE CFDFacetMatrix3
  MODULE PURE FUNCTION CFDFacetMatrix3_1(elemsd, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  END FUNCTION CFDFacetMatrix3_1
END INTERFACE CFDFacetMatrix3

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix3
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction against a scalar shape
!   function for VMS-FEM for CFD, with constant `mu` and `tau = 1`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples the viscous traction with a scalar shape function.
!
! Rows come from the gradients of the shape functions.
! Columns come from the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu`.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns1` rows and `nns2` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns1` rows and `nsd * nns2` columns.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ K_{iI,J} = \int_{\Gamma_e} 2 \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!   It is twice the matrix of [[CFDFacetMatrix13_2]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix3_test_1.F90)
!
! See also: [[CFDFacetMatrix3_1]], [[CFDFacetMatrix3_3]]

INTERFACE CFDFacetMatrix3
  MODULE PURE FUNCTION CFDFacetMatrix3_2(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant coefficient
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  END FUNCTION CFDFacetMatrix3_2
END INTERFACE CFDFacetMatrix3

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix3
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction against a scalar shape
!   function for VMS-FEM for CFD, with constant `mu` and variable `tau`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples the viscous traction with a scalar shape function.
!
! Rows come from the gradients of the shape functions.
! Columns come from the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu * tau`.
! The value `tau` is `tauvar` interpolated at the quadrature point.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns1` rows and `nns2` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns1` rows and `nsd * nns2` columns.
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ K_{iI,J} = \int_{\Gamma_e} 2 \tau \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!   It is twice the matrix of [[CFDFacetMatrix13_3]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix3_test_1.F90)
!
! See also: [[CFDFacetMatrix3_2]], [[CFDFacetMatrix3_5]]

INTERFACE CFDFacetMatrix3
  MODULE PURE FUNCTION CFDFacetMatrix3_3(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant coefficient
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, given at the quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  END FUNCTION CFDFacetMatrix3_3
END INTERFACE CFDFacetMatrix3

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix3
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction against a scalar shape
!   function for VMS-FEM for CFD, with variable `mu` and `tau = 1`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples the viscous traction with a scalar shape function.
!
! Rows come from the gradients of the shape functions.
! Columns come from the shape functions.
! Let `nns1` be the number of shape functions in `elemsd%dNdXt`.
! Let `nns2` be the number in `elemsd%N`.
! Let `nsd` be the spatial dimension.
!
! The facet integral is a sum over the quadrature points of the facet.
! The weight of each point is `js * ws * thickness * mu`.
! The value `mu` is the argument `mu` interpolated at the point.
!
! If `opt` is 1, the component index goes to the rows.
! Then `ans` has `nsd * nns1` rows and `nns2` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns1` rows and `nsd * nns2` columns.
!
! @note
! This variant uses `tau = 1`.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ K_{iI,J} = \int_{\Gamma_e} 2 \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!   It is twice the matrix of [[CFDFacetMatrix13_4]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix3_test_1.F90)
!
! See also: [[CFDFacetMatrix3_1]], [[CFDFacetMatrix3_5]]

INTERFACE CFDFacetMatrix3
  MODULE PURE FUNCTION CFDFacetMatrix3_4(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! coefficient, given at the quadrature points
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix3_4
END INTERFACE CFDFacetMatrix3

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix3
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the viscous traction against a scalar shape
!   function for VMS-FEM for CFD, with variable `mu` and `tau`.
!
! Returns the element matrix of a facet term of VMS-FEM for CFD.
! The term couples the viscous traction with a scalar shape function.
!
! Rows come from the gradients of the shape functions.
! Columns come from the shape functions.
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
! Then `ans` has `nsd * nns1` rows and `nns2` columns.
! Any other value puts the component index in the columns.
! Then `ans` has `nns1` rows and `nsd * nns2` columns.
!
! Returns:
!   ans : REAL(DFP) - facet matrix, shaped as described above.
!
! Formula:
!   $$ K_{iI,J} = \int_{\Gamma_e} 2 \tau \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!   It is twice the matrix of [[CFDFacetMatrix13_5]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix3_test_1.F90)
!
! See also: [[CFDFacetMatrix3_3]], [[CFDFacetMatrix3_4]]

INTERFACE CFDFacetMatrix3
  MODULE PURE FUNCTION CFDFacetMatrix3_5(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! coefficient, given at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, given at the quadrature points
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix3_5
END INTERFACE CFDFacetMatrix3

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix4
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} 2 N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix3_1]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix4_test_1.F90)
!
! See also: [[CFDFacetMatrix4_2]], [[CFDFacetMatrix3_1]]

INTERFACE CFDFacetMatrix4
  MODULE PURE FUNCTION CFDFacetMatrix4_1(elemsd, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  END FUNCTION CFDFacetMatrix4_1
END INTERFACE CFDFacetMatrix4

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix4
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} 2 \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix3_2]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix4_test_1.F90)
!
! See also: [[CFDFacetMatrix4_1]], [[CFDFacetMatrix4_3]]

INTERFACE CFDFacetMatrix4
  MODULE PURE FUNCTION CFDFacetMatrix4_2(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant coefficient
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  END FUNCTION CFDFacetMatrix4_2
END INTERFACE CFDFacetMatrix4

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix4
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} 2 \tau \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix3_3]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix4_test_1.F90)
!
! See also: [[CFDFacetMatrix4_2]], [[CFDFacetMatrix4_5]]

INTERFACE CFDFacetMatrix4
  MODULE PURE FUNCTION CFDFacetMatrix4_3(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant coefficient
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, given at the quadrature points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
  END FUNCTION CFDFacetMatrix4_3
END INTERFACE CFDFacetMatrix4

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix4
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} 2 \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix3_4]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix4_test_1.F90)
!
! See also: [[CFDFacetMatrix4_1]], [[CFDFacetMatrix4_5]]

INTERFACE CFDFacetMatrix4
  MODULE PURE FUNCTION CFDFacetMatrix4_4(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! coefficient, given at the quadrature points
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix4_4
END INTERFACE CFDFacetMatrix4

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix4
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} 2 \tau \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix3_5]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix4_test_1.F90)
!
! See also: [[CFDFacetMatrix4_3]], [[CFDFacetMatrix4_4]]

INTERFACE CFDFacetMatrix4
  MODULE PURE FUNCTION CFDFacetMatrix4_5(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! coefficient, given at the quadrature points
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, given at the quadrature points
    INTEGER(I4B), INTENT(IN) :: opt
  !! 1 puts the component index in the rows, other values in the columns
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix
  END FUNCTION CFDFacetMatrix4_5
END INTERFACE CFDFacetMatrix4

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix5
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_2.F90)
!
! See also: [[CFDFacetMatrix5_2]], [[CFDFacetMatrix5_3]]

INTERFACE CFDFacetMatrix5
  MODULE PURE FUNCTION CFDFacetMatrix5_1(masterElemSD, slaveElemSD, &
                                         quadMap, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix
  END FUNCTION CFDFacetMatrix5_1
END INTERFACE CFDFacetMatrix5

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the jump of the viscous traction with constant
!   viscosities, for VMS-FEM for CFD
!
! Returns the matrix of [[CFDFacetMatrix5_1]] with the viscous traction
! `2 mu d(v) n` in the rows.
!
! The viscosity is constant in each element.
! The matrix layout is the same as in [[CFDFacetMatrix5_1]].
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_2.F90)
! - [test 3](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_3.F90)
!
! See also: [[CFDFacetMatrix5_1]], [[CFDFacetMatrix5_4]]

INTERFACE CFDFacetMatrix5
  MODULE PURE FUNCTION CFDFacetMatrix5_2(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, quadMap, opt) &
                                         RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity in the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity in the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix
  END FUNCTION CFDFacetMatrix5_2
END INTERFACE CFDFacetMatrix5

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of the jump of the viscous traction with
!   constant viscosities and stabilization parameters
!
! Returns the facet matrix of [[CFDFacetMatrix5_2]], weighted by the
! stabilization parameter `tau`.
! The weight multiplies the gradient columns of each element.
! The viscosity and `tau` are constant in each element.
! The matrix layout is the same as in [[CFDFacetMatrix5_1]].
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_2.F90)
! - [test 3](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_3.F90)
!
! See also: [[CFDFacetMatrix5_2]], [[CFDFacetMatrix5_5]],
!   [[CFDFacetMatrix5_6]]

INTERFACE CFDFacetMatrix5
  MODULE PURE FUNCTION CFDFacetMatrix5_3(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, tauMaster, &
                                         tauSlave, quadMap, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity in the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity in the slave element
    REAL(DFP), INTENT(IN) :: tauMaster
  !! stabilization parameter in the master element
    REAL(DFP), INTENT(IN) :: tauSlave
  !! stabilization parameter in the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix
  END FUNCTION CFDFacetMatrix5_3
END INTERFACE CFDFacetMatrix5

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Facet matrix of the jump of the viscous traction with variable
!   viscosities, for VMS-FEM for CFD
!
! Returns the same matrix as [[CFDFacetMatrix5_2]].
! Here the viscosity is a `FEVariable_` in each element.
! The code interpolates it at the quadrature points of that element.
! The matrix layout is the same as in [[CFDFacetMatrix5_1]].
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_2.F90)
! - [test 3](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_3.F90)
!
! See also: [[CFDFacetMatrix5_2]], [[CFDFacetMatrix5_6]]

INTERFACE CFDFacetMatrix5
  MODULE PURE FUNCTION CFDFacetMatrix5_4(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, quadMap, opt) &
                                         RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity in the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity in the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix
  END FUNCTION CFDFacetMatrix5_4
END INTERFACE CFDFacetMatrix5

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of the jump of the viscous traction with
!   constant viscosities and variable stabilization parameters
!
! Returns the same matrix as [[CFDFacetMatrix5_3]].
! Here `tau` is a `FEVariable_` in each element.
! The code interpolates it at the quadrature points of that element.
! The viscosity is constant in each element.
! The matrix layout is the same as in [[CFDFacetMatrix5_1]].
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_2.F90)
! - [test 3](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_3.F90)
!
! See also: [[CFDFacetMatrix5_3]], [[CFDFacetMatrix5_6]]

INTERFACE CFDFacetMatrix5
  MODULE PURE FUNCTION CFDFacetMatrix5_5(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, tauMaster, &
                                         tauSlave, quadMap, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity in the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity in the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauMaster
  !! stabilization parameter in the master element
    TYPE(FEVariable_), INTENT(IN) :: tauSlave
  !! stabilization parameter in the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix
  END FUNCTION CFDFacetMatrix5_5
END INTERFACE CFDFacetMatrix5

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix5
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of the jump of the viscous traction with
!   variable viscosities and stabilization parameters
!
! Returns the same matrix as [[CFDFacetMatrix5_3]].
! Here the viscosity and `tau` are `FEVariable_` objects in each element.
! The code interpolates them at the quadrature points of that element.
! The matrix layout is the same as in [[CFDFacetMatrix5_1]].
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_2.F90)
! - [test 3](|base|CFDFacetMatrix/examples/CFDFacetMatrix5_test_3.F90)
!
! See also: [[CFDFacetMatrix5_3]], [[CFDFacetMatrix5_4]],
!   [[CFDFacetMatrix5_5]]

INTERFACE CFDFacetMatrix5
  MODULE PURE FUNCTION CFDFacetMatrix5_6(masterElemSD, slaveElemSD, &
                                         muMaster, muSlave, tauMaster, &
                                         tauSlave, quadMap, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity in the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity in the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauMaster
  !! stabilization parameter in the master element
    TYPE(FEVariable_), INTENT(IN) :: tauSlave
  !! stabilization parameter in the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(i)` is the slave quadrature point that matches the
  !! master quadrature point `i`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the velocity components in `ans`.
  !! If `opt` is 1, `ans` has shape `(nsd*nns, nns)`.
  !! Any other value gives the shape `(nns, nsd*nns)`.
  !! Here `nns` is the total number of nodes of both elements.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix
  END FUNCTION CFDFacetMatrix5_6
END INTERFACE CFDFacetMatrix5

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix11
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_1.F90)
!
! See also: [[CFDFacetMatrix11_2]]

INTERFACE CFDFacetMatrix11
  MODULE PURE FUNCTION CFDFacetMatrix11_1(masterElemSD, &
                                          slaveElemSD, quadMap, &
                                          nCopy) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! slave quadrature point for each master quadrature point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
  END FUNCTION CFDFacetMatrix11_1
END INTERFACE CFDFacetMatrix11

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix11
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_1.F90)
!
! See also: [[CFDFacetMatrix11_1]], [[CFDFacetMatrix11_3]],
!   [[CFDFacetMatrix11_4]]

INTERFACE CFDFacetMatrix11
  MODULE PURE FUNCTION CFDFacetMatrix11_2(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, quadMap, nCopy) &
                                          RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity of the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! slave quadrature point for each master quadrature point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
  END FUNCTION CFDFacetMatrix11_2
END INTERFACE CFDFacetMatrix11

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix11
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_1.F90)
!
! See also: [[CFDFacetMatrix11_2]], [[CFDFacetMatrix11_5]]

INTERFACE CFDFacetMatrix11
  MODULE PURE FUNCTION CFDFacetMatrix11_3(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, tauvar, &
                                          quadMap, nCopy) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity of the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! slave quadrature point for each master quadrature point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
  END FUNCTION CFDFacetMatrix11_3
END INTERFACE CFDFacetMatrix11

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix11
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_1.F90)
! - [test 3](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_3.F90)
!
! See also: [[CFDFacetMatrix11_2]], [[CFDFacetMatrix11_5]]

INTERFACE CFDFacetMatrix11
  MODULE PURE FUNCTION CFDFacetMatrix11_4(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, quadMap, nCopy) &
                                          RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity of the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! slave quadrature point for each master quadrature point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
  END FUNCTION CFDFacetMatrix11_4
END INTERFACE CFDFacetMatrix11

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix11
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_2.F90)
! - [test 3](|base|CFDFacetMatrix/examples/CFDFacetMatrix11_test_3.F90)
!
! See also: [[CFDFacetMatrix11_3]], [[CFDFacetMatrix11_4]]

INTERFACE CFDFacetMatrix11
  MODULE PURE FUNCTION CFDFacetMatrix11_5(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, tauvar, &
                                          quadMap, nCopy) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity of the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity of the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! slave quadrature point for each master quadrature point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns1 + nns2, nns1 + nns2) without `nCopy`
  END FUNCTION CFDFacetMatrix11_5
END INTERFACE CFDFacetMatrix11

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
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
!   $$ K_{IJ} = \int_{\Gamma_e} \frac{\partial N^I}{\partial n}
!   \frac{\partial N^J}{\partial n} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix12_test_1.F90)
!
! See also: [[CFDFacetMatrix12_2]]

INTERFACE CFDFacetMatrix12
  MODULE PURE FUNCTION CFDFacetMatrix12_1(elemsd, nCopy) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns, nns) without `nCopy`
  END FUNCTION CFDFacetMatrix12_1
END INTERFACE CFDFacetMatrix12

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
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
!   $$ K_{IJ} = \int_{\Gamma_e} \mu^2 \frac{\partial N^I}{\partial n}
!   \frac{\partial N^J}{\partial n} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix12_test_1.F90)
!
! See also: [[CFDFacetMatrix12_1]], [[CFDFacetMatrix12_4]]

INTERFACE CFDFacetMatrix12
  MODULE PURE FUNCTION CFDFacetMatrix12_2(elemsd, mu, nCopy) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant viscosity
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns, nns) without `nCopy`
  END FUNCTION CFDFacetMatrix12_2
END INTERFACE CFDFacetMatrix12

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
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
!   $$ K_{IJ} = \int_{\Gamma_e} \tau \mu^2 \frac{\partial N^I}{\partial n}
!   \frac{\partial N^J}{\partial n} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix12_test_1.F90)
!
! See also: [[CFDFacetMatrix12_2]], [[CFDFacetMatrix12_5]]

INTERFACE CFDFacetMatrix12
  MODULE PURE FUNCTION CFDFacetMatrix12_3(elemsd, mu, tauvar, nCopy) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant viscosity
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! parameter `tau`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns, nns) without `nCopy`
  END FUNCTION CFDFacetMatrix12_3
END INTERFACE CFDFacetMatrix12

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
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
!   $$ K_{IJ} = \int_{\Gamma_e} \mu^2 \frac{\partial N^I}{\partial n}
!   \frac{\partial N^J}{\partial n} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix12_test_1.F90)
!
! See also: [[CFDFacetMatrix12_2]], [[CFDFacetMatrix12_5]]

INTERFACE CFDFacetMatrix12
  MODULE PURE FUNCTION CFDFacetMatrix12_4(elemsd, mu, nCopy) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns, nns) without `nCopy`
  END FUNCTION CFDFacetMatrix12_4
END INTERFACE CFDFacetMatrix12

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix12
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
!   $$ K_{IJ} = \int_{\Gamma_e} \tau \mu^2 \frac{\partial N^I}{\partial n}
!   \frac{\partial N^J}{\partial n} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix12_test_1.F90)
!
! See also: [[CFDFacetMatrix12_3]], [[CFDFacetMatrix12_4]]

INTERFACE CFDFacetMatrix12
  MODULE PURE FUNCTION CFDFacetMatrix12_5(elemsd, mu, tauvar, nCopy) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! parameter `tau`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nCopy
  !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, size (nns, nns) without `nCopy`
  END FUNCTION CFDFacetMatrix12_5
END INTERFACE CFDFacetMatrix12

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix13
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the shape functions.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the velocity test function
! with the normal component of the pressure.
! The integral runs over the facet.
! This version has no coefficient.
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
!   $$ K_{iI,J} = \int_{\Gamma_e} \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix13_test_1.F90)
!
! See also: [[CFDFacetMatrix14_1]]

INTERFACE CFDFacetMatrix13
  MODULE PURE FUNCTION CFDFacetMatrix13_1(elemsd, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  END FUNCTION CFDFacetMatrix13_1
END INTERFACE CFDFacetMatrix13

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix13
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the shape functions, scaled by a constant.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the velocity test function
! with the normal component of the pressure.
! The integral runs over the facet.
! This version uses the coefficient `mu`, a constant viscosity.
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
!   $$ K_{iI,J} = \int_{\Gamma_e} \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix13_test_1.F90)
!
! See also: [[CFDFacetMatrix14_2]]

INTERFACE CFDFacetMatrix13
  MODULE PURE FUNCTION CFDFacetMatrix13_2(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant viscosity
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  END FUNCTION CFDFacetMatrix13_2
END INTERFACE CFDFacetMatrix13

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix13
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the shape functions, scaled by a constant and a
!   variable.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the velocity test function
! with the normal component of the pressure.
! The integral runs over the facet.
! This version uses the coefficient `mu * tau`.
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
!   $$ K_{iI,J} = \int_{\Gamma_e} \tau \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix13_test_1.F90)
!
! See also: [[CFDFacetMatrix14_3]]

INTERFACE CFDFacetMatrix13
  MODULE PURE FUNCTION CFDFacetMatrix13_3(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant viscosity
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, interpolated at the integration points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  END FUNCTION CFDFacetMatrix13_3
END INTERFACE CFDFacetMatrix13

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix13
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the shape functions, scaled by a variable.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the velocity test function
! with the normal component of the pressure.
! The integral runs over the facet.
! This version uses the coefficient `mu`.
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
!   $$ K_{iI,J} = \int_{\Gamma_e} \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix13_test_1.F90)
!
! See also: [[CFDFacetMatrix14_4]]

INTERFACE CFDFacetMatrix13
  MODULE PURE FUNCTION CFDFacetMatrix13_4(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity, interpolated at the integration points
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix13_4
END INTERFACE CFDFacetMatrix13

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix13
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Returns the facet matrix that couples the normal derivative of
!   the test function with the shape functions, scaled by two variables.
!
! Builds the element matrix of a facet term in VMS-FEM for CFD.
! The term couples the normal derivative of the velocity test function
! with the normal component of the pressure.
! The integral runs over the facet.
! This version uses the coefficient `mu * tau`.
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
!   $$ K_{iI,J} = \int_{\Gamma_e} \tau \mu \frac{\partial N^I}{\partial n}
!   n_i N^J dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix13_test_1.F90)
!
! See also: [[CFDFacetMatrix14_5]]

INTERFACE CFDFacetMatrix13
  MODULE PURE FUNCTION CFDFacetMatrix13_5(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity, interpolated at the integration points
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, interpolated at the integration points
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix13_5
END INTERFACE CFDFacetMatrix13

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix14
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
! This is the transpose of [[CFDFacetMatrix13_1]], with `opt` swapped.
! This version has no coefficient.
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix13_1]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix14_test_1.F90)
!
! See also: [[CFDFacetMatrix13_1]]

INTERFACE CFDFacetMatrix14
  MODULE PURE FUNCTION CFDFacetMatrix14_1(elemsd, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  END FUNCTION CFDFacetMatrix14_1
END INTERFACE CFDFacetMatrix14

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix14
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
! This is the transpose of [[CFDFacetMatrix13_2]], with `opt` swapped.
! This version uses the coefficient `mu`, a constant viscosity.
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix13_2]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix14_test_1.F90)
!
! See also: [[CFDFacetMatrix13_2]]

INTERFACE CFDFacetMatrix14
  MODULE PURE FUNCTION CFDFacetMatrix14_2(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant viscosity
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  END FUNCTION CFDFacetMatrix14_2
END INTERFACE CFDFacetMatrix14

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix14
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
! This is the transpose of [[CFDFacetMatrix13_3]], with `opt` swapped.
! This version uses the coefficient `mu * tau`.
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} \tau \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix13_3]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix14_test_1.F90)
!
! See also: [[CFDFacetMatrix13_3]]

INTERFACE CFDFacetMatrix14
  MODULE PURE FUNCTION CFDFacetMatrix14_3(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: mu
  !! constant viscosity
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, interpolated at the integration points
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
  END FUNCTION CFDFacetMatrix14_3
END INTERFACE CFDFacetMatrix14

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix14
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
! This is the transpose of [[CFDFacetMatrix13_4]], with `opt` swapped.
! This version uses the coefficient `mu`.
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix13_4]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix14_test_1.F90)
!
! See also: [[CFDFacetMatrix13_4]]

INTERFACE CFDFacetMatrix14
  MODULE PURE FUNCTION CFDFacetMatrix14_4(elemsd, mu, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity, interpolated at the integration points
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix14_4
END INTERFACE CFDFacetMatrix14

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix14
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
! This is the transpose of [[CFDFacetMatrix13_5]], with `opt` swapped.
! This version uses the coefficient `mu * tau`.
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
!   $$ K_{I,jJ} = \int_{\Gamma_e} \tau \mu N^I n_j
!   \frac{\partial N^J}{\partial n} dS $$
!   It is the transpose of [[CFDFacetMatrix13_5]].
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix14_test_1.F90)
!
! See also: [[CFDFacetMatrix13_5]]

INTERFACE CFDFacetMatrix14
  MODULE PURE FUNCTION CFDFacetMatrix14_5(elemsd, mu, tauvar, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: mu
  !! viscosity, interpolated at the integration points
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, interpolated at the integration points
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix14_5
END INTERFACE CFDFacetMatrix14

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix15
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
!   $$ K_{iI,J} = \int_{\Gamma_e}
!   [\![ \frac{\partial N^I}{\partial n} ]\!]
!   \frac{1}{2} \frac{\partial N^J}{\partial x_i} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_1.F90)
!
! See also: [[CFDFacetMatrix15_2]]

INTERFACE CFDFacetMatrix15
  MODULE PURE FUNCTION CFDFacetMatrix15_1(masterElemSD, slaveElemSD, &
                                          quadMap, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix15_1
END INTERFACE CFDFacetMatrix15

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix15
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
!   $$ K_{iI,J} = \int_{\Gamma_e}
!   [\![ \mu \frac{\partial N^I}{\partial n} ]\!]
!   \frac{1}{2} \frac{\partial N^J}{\partial x_i} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_1.F90)
!
! See also: [[CFDFacetMatrix15_1]]

INTERFACE CFDFacetMatrix15
  MODULE PURE FUNCTION CFDFacetMatrix15_2(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, quadMap, opt) &
                                          RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity `mu` of the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity `mu` of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix15_2
END INTERFACE CFDFacetMatrix15

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix15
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
!   $$ K_{iI,J} = \int_{\Gamma_e}
!   [\![ \mu \frac{\partial N^I}{\partial n} ]\!]
!   \frac{1}{2} \tau \frac{\partial N^J}{\partial x_i} dS $$
!   $\tau$ is the value of the side that node $J$ belongs to.
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_1.F90)
!
! See also: [[CFDFacetMatrix15_1]]

INTERFACE CFDFacetMatrix15
  MODULE PURE FUNCTION CFDFacetMatrix15_3(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, tauMaster, &
                                          tauSlave, quadMap, opt) &
                                          RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity `mu` of the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity `mu` of the slave element
    REAL(DFP), INTENT(IN) :: tauMaster
  !! stabilisation parameter `tau` of the master element
    REAL(DFP), INTENT(IN) :: tauSlave
  !! stabilisation parameter `tau` of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix15_3
END INTERFACE CFDFacetMatrix15

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix15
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
!   $$ K_{iI,J} = \int_{\Gamma_e}
!   [\![ \mu \frac{\partial N^I}{\partial n} ]\!]
!   \frac{1}{2} \frac{\partial N^J}{\partial x_i} dS $$
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_2.F90)
!
! See also: [[CFDFacetMatrix15_1]]

INTERFACE CFDFacetMatrix15
  MODULE PURE FUNCTION CFDFacetMatrix15_4(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, quadMap, opt) &
                                          RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity `mu` of the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity `mu` of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix15_4
END INTERFACE CFDFacetMatrix15

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix15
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
!   $$ K_{iI,J} = \int_{\Gamma_e}
!   [\![ \mu \frac{\partial N^I}{\partial n} ]\!]
!   \frac{1}{2} \tau \frac{\partial N^J}{\partial x_i} dS $$
!   $\tau$ is the value of the side that node $J$ belongs to.
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_1.F90)
!
! See also: [[CFDFacetMatrix15_1]]

INTERFACE CFDFacetMatrix15
  MODULE PURE FUNCTION CFDFacetMatrix15_5(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, tauMaster, &
                                          tauSlave, quadMap, opt) &
                                          RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    REAL(DFP), INTENT(IN) :: muMaster
  !! viscosity `mu` of the master element
    REAL(DFP), INTENT(IN) :: muSlave
  !! viscosity `mu` of the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauMaster
  !! stabilisation parameter `tau` of the master element
    TYPE(FEVariable_), INTENT(IN) :: tauSlave
  !! stabilisation parameter `tau` of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix15_5
END INTERFACE CFDFacetMatrix15

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix15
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
!   $$ K_{iI,J} = \int_{\Gamma_e}
!   [\![ \mu \frac{\partial N^I}{\partial n} ]\!]
!   \frac{1}{2} \tau \frac{\partial N^J}{\partial x_i} dS $$
!   $\tau$ is the value of the side that node $J$ belongs to.
!
! Examples
!
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_1.F90)
! - [test 2](|base|CFDFacetMatrix/examples/CFDFacetMatrix15_test_2.F90)
!
! See also: [[CFDFacetMatrix15_1]]

INTERFACE CFDFacetMatrix15
  MODULE PURE FUNCTION CFDFacetMatrix15_6(masterElemSD, slaveElemSD, &
                                          muMaster, muSlave, tauMaster, &
                                          tauSlave, quadMap, opt) &
                                          RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: masterElemSD
  !! shape data of the master element on the facet
    CLASS(ElemshapeData_), INTENT(IN) :: slaveElemSD
  !! shape data of the slave element on the facet
    TYPE(FEVariable_), INTENT(IN) :: muMaster
  !! viscosity `mu` of the master element
    TYPE(FEVariable_), INTENT(IN) :: muSlave
  !! viscosity `mu` of the slave element
    TYPE(FEVariable_), INTENT(IN) :: tauMaster
  !! stabilisation parameter `tau` of the master element
    TYPE(FEVariable_), INTENT(IN) :: tauSlave
  !! stabilisation parameter `tau` of the slave element
    INTEGER(I4B), INTENT(IN) :: quadMap(:)
  !! `quadMap(ips)` is the slave point that matches master point `ips`
    INTEGER(I4B), INTENT(IN) :: opt
  !! layout of the result, 1 for row blocks, otherwise column blocks
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix, see the shapes in the description
  END FUNCTION CFDFacetMatrix15_6
END INTERFACE CFDFacetMatrix15

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix21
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix21_test_1.F90)
!
! See also: [[CFDFacetMatrix21_2]], [[CFDFacetMatrix21_3]]

INTERFACE CFDFacetMatrix21
  MODULE PURE FUNCTION CFDFacetMatrix21_1(elemsd) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet, including the normal
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix, shape `(nns, nns)`
  END FUNCTION CFDFacetMatrix21_1
END INTERFACE CFDFacetMatrix21

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix21
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of a pressure test function against the
!   normal derivative of the pressure, with a constant weight
!
! Returns the facet matrix of [[CFDFacetMatrix21_1]], multiplied by the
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix21_test_1.F90)
!
! See also: [[CFDFacetMatrix21_1]], [[CFDFacetMatrix21_3]]

INTERFACE CFDFacetMatrix21
  MODULE PURE FUNCTION CFDFacetMatrix21_2(elemsd, tauvar) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet, including the normal
    REAL(DFP), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, constant on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix, shape `(nns, nns)`
  END FUNCTION CFDFacetMatrix21_2
END INTERFACE CFDFacetMatrix21

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix21
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-24
! summary: Weighted facet matrix of a pressure test function against the
!   normal derivative of the pressure, with a variable weight
!
! Returns the facet matrix of [[CFDFacetMatrix21_1]], weighted by the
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix21_test_1.F90)
!
! See also: [[CFDFacetMatrix21_1]], [[CFDFacetMatrix21_2]]

INTERFACE CFDFacetMatrix21
  MODULE PURE FUNCTION CFDFacetMatrix21_3(elemsd, tauvar) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet, including the normal
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilization parameter `tau`, defined on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! the facet matrix, shape `(nns, nns)`
  END FUNCTION CFDFacetMatrix21_3
END INTERFACE CFDFacetMatrix21

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix22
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix22_test_1.F90)
!
! See also: [[CFDFacetMatrix22_2]], [[CFDFacetMatrix22_3]]

INTERFACE CFDFacetMatrix22
  MODULE PURE FUNCTION CFDFacetMatrix22_1(elemsd) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix of shape `(nns2, nns1)`
  END FUNCTION CFDFacetMatrix22_1
END INTERFACE CFDFacetMatrix22

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix22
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix22_test_1.F90)
!
! See also: [[CFDFacetMatrix22_1]], [[CFDFacetMatrix22_3]]

INTERFACE CFDFacetMatrix22
  MODULE PURE FUNCTION CFDFacetMatrix22_2(elemsd, tauvar) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    REAL(DFP), INTENT(IN) :: tauvar
  !! constant stabilisation parameter `tau`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix of shape `(nns2, nns1)`
  END FUNCTION CFDFacetMatrix22_2
END INTERFACE CFDFacetMatrix22

!----------------------------------------------------------------------------
!                                                           CFDFacetMatrix22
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
! - [test 1](|base|CFDFacetMatrix/examples/CFDFacetMatrix22_test_1.F90)
!
! See also: [[CFDFacetMatrix22_1]], [[CFDFacetMatrix22_2]]

INTERFACE CFDFacetMatrix22
  MODULE PURE FUNCTION CFDFacetMatrix22_3(elemsd, tauvar) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: elemsd
  !! shape data of the element on the facet
    TYPE(FEVariable_), INTENT(IN) :: tauvar
  !! stabilisation parameter `tau` as a finite element variable
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! facet matrix of shape `(nns2, nns1)`
  END FUNCTION CFDFacetMatrix22_3
END INTERFACE CFDFacetMatrix22

END MODULE CFDFacetMatrix_Method
