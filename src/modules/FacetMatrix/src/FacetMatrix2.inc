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

PUBLIC :: FacetMatrix2

!----------------------------------------------------------------------------
!                                                              FacetMatrix2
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
! - [test 1](|base|FacetMatrix/examples/FacetMatrix2_test_1.F90)
!
! See also: [[FacetMatrix2_2]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix2_1( elemsd ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix2_1
END INTERFACE

INTERFACE FacetMatrix2
  MODULE PROCEDURE FacetMatrix2_1
END INTERFACE FacetMatrix2

!----------------------------------------------------------------------------
!                                                              FacetMatrix2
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
! - [test 1](|base|FacetMatrix/examples/FacetMatrix2_test_1.F90)
!
! See also: [[FacetMatrix2_1]], [[FacetMatrix2_3]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix2_2( elemsd, mu ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! viscosity
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix2_2
END INTERFACE

INTERFACE FacetMatrix2
  MODULE PROCEDURE FacetMatrix2_2
END INTERFACE FacetMatrix2

!----------------------------------------------------------------------------
!                                                              FacetMatrix2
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
! - [test 1](|base|FacetMatrix/examples/FacetMatrix2_test_1.F90)
!
! See also: [[FacetMatrix2_2]], [[FacetMatrix2_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix2_3( elemsd, mu, tauvar ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  REAL( DFP ), INTENT( IN ) :: mu
  !! viscosity
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix2_3
END INTERFACE

INTERFACE FacetMatrix2
  MODULE PROCEDURE FacetMatrix2_3
END INTERFACE FacetMatrix2

!----------------------------------------------------------------------------
!                                                              FacetMatrix2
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
! - [test 1](|base|FacetMatrix/examples/FacetMatrix2_test_1.F90)
!
! See also: [[FacetMatrix2_2]], [[FacetMatrix2_5]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix2_4( elemsd, mu ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! viscosity
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix2_4
END INTERFACE

INTERFACE FacetMatrix2
  MODULE PROCEDURE FacetMatrix2_4
END INTERFACE FacetMatrix2

!----------------------------------------------------------------------------
!                                                              FacetMatrix2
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
! - [test 1](|base|FacetMatrix/examples/FacetMatrix2_test_1.F90)
!
! See also: [[FacetMatrix2_3]], [[FacetMatrix2_4]]

INTERFACE
MODULE PURE FUNCTION FacetMatrix2_5( elemsd, mu, tauvar ) RESULT( ans )
  CLASS( ElemshapeData_ ), INTENT( IN ) :: elemsd
  !! shape data of the element on the facet
  TYPE( FEVariable_ ), INTENT( IN ) :: mu
  !! viscosity
  TYPE( FEVariable_ ), INTENT( IN ) :: tauvar
  !! stabilization parameter `tau`
  REAL( DFP ), ALLOCATABLE :: ans( :, : )
  !! facet matrix
END FUNCTION FacetMatrix2_5
END INTERFACE

INTERFACE FacetMatrix2
  MODULE PROCEDURE FacetMatrix2_5
END INTERFACE FacetMatrix2
