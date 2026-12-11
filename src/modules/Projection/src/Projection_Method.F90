! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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
! date: 2025-12-01
! summary: Projection methods that compute DOF values of a function
!
! This module computes degree of freedom (DOF) values by L2 projection.
! The function has values at the quadrature points of an element.
! The methods use the shape function data in `ElemShapeData_`.
! They cover functions of space and functions of space and time.

MODULE Projection_Method
USE BaseType, ONLY: ElemShapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: GetL2ProjectionDOFValueFromQuadrature

!----------------------------------------------------------------------------
!                                                     GetL2ProjectionDOFValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: L2 projection of a function of space onto the shape functions
!
! Computes the DOF values of the L2 projection of a function of space.
! You pass the function values at the quadrature points of `elemsd`.
!
! 1. Build the mass matrix from `elemsd`.
! 2. Build the load vector from `func`.
! 3. Solve the linear system with an LU decomposition.
!
! The routine writes the DOF values to `ans(1:tsize)`.
!
! @note
! `func` must hold at least `elemsd%nips` values. Debug builds check
! the sizes of all arrays.
! @endnote
!
! @note
! The mass matrix is singular if `elemsd` has too few quadrature points.
! Debug builds then stop with an error. Release builds do not check it,
! and `ans` is not valid.
! @endnote
!
! Changes:
!   - 2026-12-11: Debug builds check the array sizes and the LU status
!   - 2026-12-11: The input arguments are `INTENT(IN)`
!
! Examples
!
! - [test 1](|base|Projection/examples/GetL2ProjectionDOFValueFromQuadrature_test_1.F90)
! - [test 5](|base|Projection/examples/GetL2ProjectionDOFValueFromQuadrature_test_5.F90)
!   with a singular mass matrix and with small arrays
! - [test 6](|base|Projection/examples/GetL2ProjectionDOFValueFromQuadrature_test_6.F90)
!   with an expression for `func`
!
! See also: [[obj_GetL2ProjectionDOFValueFromQuadrature2]],
! [[obj_GetL2ProjectionDOFValueFromQuadrature3]]

INTERFACE
  MODULE SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature1( &
    elemsd, func, ans, tsize, massMat, ipiv, skipVertices, tVertices)
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd
    !! shape function data of the element, with `elemsd%nips`
    !! quadrature points and `elemsd%nns` shape functions
    REAL(DFP), INTENT(IN) :: func(:)
    !! values of the function at the quadrature points,
    !! size at least `elemsd%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values of the projection, written in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of DOF values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! work space for the mass matrix, at least `tsize` by `tsize`
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! work space for the pivot indices of the LU decomposition,
    !! size at least `tsize`
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, the routine skips the vertex DOFs and projects only
    !! the remaining (bubble) DOFs
    INTEGER(I4B), INTENT(IN) :: tVertices
    !! total number of vertex DOFs, used when `skipVertices` is true
  END SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature1
END INTERFACE

INTERFACE GetL2ProjectionDOFValueFromQuadrature
  MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature1
END INTERFACE GetL2ProjectionDOFValueFromQuadrature

!----------------------------------------------------------------------------
!                                                     GetL2ProjectionDOFValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: L2 projection of a function of space and time
!
! Computes the DOF values of the L2 projection of a function of space
! and time. You pass the function values at the quadrature points.
! The space points come from `elemsd`.
! The time points come from `timeElemsd`.
!
! 1. Build the space-time mass matrix.
! 2. Build the space-time load vector from `func`.
! 3. Solve the linear system with an LU decomposition.
!
! The routine writes the DOF values to `ans(1:tsize)`.
!
! @note
! `func` must have at least `elemsd%nips` rows and `timeElemsd%nips`
! columns. Debug builds check the sizes of all arrays.
! @endnote
!
! @note
! The mass matrix is singular if there are too few quadrature points in
! space or time. Debug builds then stop with an error. Release builds do
! not check it, and `ans` is not valid.
! @endnote
!
! Changes:
!   - 2026-12-11: Debug builds check the array sizes and the LU status
!   - 2026-12-11: The input arguments are `INTENT(IN)`
!
! Examples
!
! - [test 2](|base|Projection/examples/GetL2ProjectionDOFValueFromQuadrature_test_2.F90)
! - [test 6](|base|Projection/examples/GetL2ProjectionDOFValueFromQuadrature_test_6.F90)
!   with an expression for `func`
!
! See also: [[obj_GetL2ProjectionDOFValueFromQuadrature1]],
! [[obj_GetL2ProjectionDOFValueFromQuadrature4]]

INTERFACE
  MODULE SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature2( &
    elemsd, timeElemsd, func, ans, tsize, massMat, ipiv, &
    skipVertices, tSpaceVertices, tTimeVertices)
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, timeElemsd
    !! `elemsd` is the shape function data of the space element.
    !! `timeElemsd` is the shape function data of the time element.
    REAL(DFP), INTENT(IN) :: func(:, :)
    !! values of the function at the quadrature points.
    !! Row `i` is the `i`-th space quadrature point.
    !! Column `j` is the `j`-th time quadrature point.
    !! Size at least `elemsd%nips` by `timeElemsd%nips`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values of the projection in DOF format,
    !! written in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of DOF values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! work space for the space-time mass matrix.
    !! Size at least `nns * nnt` by `nns * nnt`, where `nns` and `nnt`
    !! are the numbers of space and time shape functions.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! work space for the pivot indices of the LU decomposition,
    !! size at least `nns * nnt`
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, the routine skips the vertex DOFs and projects only
    !! the remaining (bubble) DOFs
    INTEGER(I4B), INTENT(IN) :: tSpaceVertices
    !! total number of vertex DOFs in space,
    !! used when `skipVertices` is true
    INTEGER(I4B), INTENT(IN) :: tTimeVertices
    !! total number of vertex DOFs in time,
    !! used when `skipVertices` is true
  END SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature2
END INTERFACE

INTERFACE GetL2ProjectionDOFValueFromQuadrature
  MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature2
END INTERFACE GetL2ProjectionDOFValueFromQuadrature

!----------------------------------------------------------------------------
!                                                     GetL2ProjectionDOFValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: L2 projection of the constant function 1 in space
!
! Computes the DOF values of the L2 projection of the function that is
! equal to 1 everywhere. You pass no function values.
!
! The routine writes the DOF values to `ans(1:tsize)`.
!
! @note
! The mass matrix is singular if `elemsd` has too few quadrature points.
! Debug builds then stop with an error. Release builds do not check it,
! and `ans` is not valid.
! @endnote
!
! Changes:
!   - 2026-12-11: Debug builds check the array sizes and the LU status
!   - 2026-12-11: The input arguments are `INTENT(IN)`
!
! Examples
!
! - [test 3](|base|Projection/examples/GetL2ProjectionDOFValueFromQuadrature_test_3.F90)
!
! See also: [[obj_GetL2ProjectionDOFValueFromQuadrature1]]

INTERFACE
  MODULE SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature3( &
    elemsd, ans, tsize, massMat, ipiv, skipVertices, tVertices)
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd
    !! shape function data of the element, with `elemsd%nips`
    !! quadrature points and `elemsd%nns` shape functions
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values of the projection, written in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of DOF values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! work space for the mass matrix, at least `tsize` by `tsize`
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! work space for the pivot indices of the LU decomposition,
    !! size at least `tsize`
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, the routine skips the vertex DOFs and projects only
    !! the remaining (bubble) DOFs
    INTEGER(I4B), INTENT(IN) :: tVertices
    !! total number of vertex DOFs, used when `skipVertices` is true
  END SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature3
END INTERFACE

INTERFACE GetL2ProjectionDOFValueFromQuadrature
  MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature3
END INTERFACE GetL2ProjectionDOFValueFromQuadrature

!----------------------------------------------------------------------------
!                                                     GetL2ProjectionDOFValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-12-01
! summary: L2 projection of the constant function 1 in space and time
!
! Computes the DOF values of the L2 projection of the constant 1.
! The constant 1 holds everywhere in space and time.
! You pass no function values.
!
! The routine writes the DOF values to `ans(1:tsize)`.
!
! @note
! The mass matrix is singular if there are too few quadrature points in
! space or time. Debug builds then stop with an error. Release builds do
! not check it, and `ans` is not valid.
! @endnote
!
! Changes:
!   - 2026-12-11: Debug builds check the array sizes and the LU status
!   - 2026-12-11: The input arguments are `INTENT(IN)`
!
! Examples
!
! - [test 4](|base|Projection/examples/GetL2ProjectionDOFValueFromQuadrature_test_4.F90)
!
! See also: [[obj_GetL2ProjectionDOFValueFromQuadrature2]]

INTERFACE
  MODULE SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature4( &
    elemsd, timeElemsd, ans, tsize, massMat, ipiv, &
    skipVertices, tSpaceVertices, tTimeVertices)
    TYPE(ElemShapeData_), INTENT(IN) :: elemsd, timeElemsd
    !! `elemsd` is the shape function data of the space element.
    !! `timeElemsd` is the shape function data of the time element.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! DOF values of the projection in DOF format,
    !! written in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of DOF values written in `ans`
    REAL(DFP), INTENT(INOUT) :: massMat(:, :)
    !! work space for the space-time mass matrix.
    !! Size at least `nns * nnt` by `nns * nnt`, where `nns` and `nnt`
    !! are the numbers of space and time shape functions.
    INTEGER(I4B), INTENT(INOUT) :: ipiv(:)
    !! work space for the pivot indices of the LU decomposition,
    !! size at least `nns * nnt`
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! if true, the routine skips the vertex DOFs and projects only
    !! the remaining (bubble) DOFs
    INTEGER(I4B), INTENT(IN) :: tSpaceVertices
    !! total number of vertex DOFs in space,
    !! used when `skipVertices` is true
    INTEGER(I4B), INTENT(IN) :: tTimeVertices
    !! total number of vertex DOFs in time,
    !! used when `skipVertices` is true
  END SUBROUTINE obj_GetL2ProjectionDOFValueFromQuadrature4
END INTERFACE

INTERFACE GetL2ProjectionDOFValueFromQuadrature
  MODULE PROCEDURE obj_GetL2ProjectionDOFValueFromQuadrature4
END INTERFACE GetL2ProjectionDOFValueFromQuadrature

END MODULE Projection_Method
