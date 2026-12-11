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

MODULE STForceVector_Method
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableVector_
USE BaseType, ONLY: FEVariableMatrix_
USE GlobalData, ONLY: I4B, DFP, LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: STForceVector
PUBLIC :: STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector without a coefficient
!
! Returns the space time force vector of the test functions.
! The function allocates `ans` with the right size.
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVector_test_1.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector1(test) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector1
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector without a coefficient, without
!   allocation
!
! Computes the space time force vector of the test functions.
! Writes it into the existing array `ans`.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVector_test_1.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_1(test, ans, nrow, ncol, &
                                             scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_1
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar coefficient
!
! Returns the space time force vector for a scalar coefficient `c`.
! The function allocates `ans` with the right size.
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector2(test, c, crank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank of `c`, scalar
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector2
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar coefficient, without
!   allocation
!
! Computes the space time force vector for a scalar coefficient `c`.
! Writes it into the existing array `ans`.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_2( &
    test, c, crank, ans, nrow, ncol, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank of `c`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_2
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a vector coefficient
!
! Returns the space time force vector for a vector coefficient `c`.
! The function allocates `ans` with the right size.
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{i} \, ds \, dt $$
!
! Examples
!
! - [test 3](|base|STForceVector/examples/STForceVector_test_3.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector3(test, c, crank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! space time force vector
    !! first index: component of `c`
    !! second index: space node
    !! third index: time node
  END FUNCTION obj_STForceVector3
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a vector coefficient, without
!   allocation
!
! Computes the space time force vector for a vector coefficient `c`.
! Writes it into the existing array `ans`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`.
! It sets `dim1`, `dim2` and `dim3`. The array `ans` must be large
! enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{i} \, ds \, dt $$
!
! Examples
!
! - [test 3](|base|STForceVector/examples/STForceVector_test_3.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_3( &
    test, c, crank, ans, dim1, dim2, dim3, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of components of `c`, number of space nodes,
    !! number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_3
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a matrix coefficient
!
! Returns the space time force vector for a matrix coefficient `c`.
! The function allocates `ans` with the right size.
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{ij} \, ds \, dt $$
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector4(test, c, crank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableMatrix_), INTENT(IN) :: crank
    !! rank of `c`, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space time force vector
    !! first index: row of `c`
    !! second index: column of `c`
    !! third index: space node
    !! fourth index: time node
  END FUNCTION obj_STForceVector4
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a matrix coefficient, without
!   allocation
!
! Computes the space time force vector for a matrix coefficient `c`.
! Writes it into the existing array `ans`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! It sets `dim1` to `dim4`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! `c` can have at most 3 rows and 3 columns.
! @endnote
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{ij} \, ds \, dt $$
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_4( &
    test, c, crank, ans, dim1, dim2, dim3, dim4, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableMatrix_), INTENT(IN) :: crank
    !! rank of `c`, matrix
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! number of rows of `c`, number of columns of `c`,
    !! number of space nodes, number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_4
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with two scalar coefficients
!
! Returns the space time force vector with two scalar coefficients
! `c1` and `c2`. The function allocates `ans` with the right size.
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c_{1} c_{2} \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector5(test, c1, c1rank, c2, c2rank) &
    RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! first scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! second scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector5
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with two scalar coefficients,
!   without allocation
!
! Computes the space time force vector with two scalar coefficients
! `c1` and `c2`. Writes it into the existing array `ans`.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c_{1} c_{2} \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
! - [test 5](|base|STForceVector/examples/STForceVector_test_5.F90)
!   with `scale` and `addContribution`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_5( &
    test, c1, c1rank, c2, c2rank, ans, nrow, ncol, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! first scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! second scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_5
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar and a vector coefficient
!
! Returns the space time force vector for a scalar coefficient `c1`
! and a vector coefficient `c2`.
! The function allocates `ans` with the right size.
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,i} \, ds \, dt $$
!
! Examples
!
! - [test 5](|base|STForceVector/examples/STForceVector_test_5.F90)
! - [test 8](|base|STForceVector/examples/STForceVector_test_8.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector6(test, c1, c1rank, c2, c2rank) &
    RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! space time force vector
    !! first index: component of `c2`
    !! second index: space node
    !! third index: time node
  END FUNCTION obj_STForceVector6
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar and a vector coefficient,
!   without allocation
!
! Computes the space time force vector for a scalar coefficient `c1`
! and a vector coefficient `c2`.
! Writes it into the existing array `ans`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`. It sets `dim1`,
! `dim2` and `dim3`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,i} \, ds \, dt $$
!
! Examples
!
! - [test 5](|base|STForceVector/examples/STForceVector_test_5.F90)
! - [test 8](|base|STForceVector/examples/STForceVector_test_8.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_6( &
    test, c1, c1rank, c2, c2rank, ans, dim1, dim2, dim3, scale, &
    addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of components of `c2`, space nodes and time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_6
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar and a matrix coefficient
!
! Returns the space time force vector for a scalar coefficient `c1`
! and a matrix coefficient `c2`.
! The function allocates `ans` with the right size.
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,ij} \, ds \, dt $$
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector7(test, c1, c1rank, c2, c2rank) &
    RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank of `c2`, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space time force vector
    !! first index: row of `c2`
    !! second index: column of `c2`
    !! third index: space node
    !! fourth index: time node
  END FUNCTION obj_STForceVector7
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar and a matrix coefficient,
!   without allocation
!
! Computes the space time force vector for a scalar coefficient `c1`
! and a matrix coefficient `c2`.
! Writes it into the existing array `ans`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`. It sets
! `dim1` to `dim4`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,ij} \, ds \, dt $$
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_7( &
    test, c1, c1rank, c2, c2rank, ans, dim1, dim2, dim3, dim4, &
    scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank of `c2`, matrix
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! number of rows and columns of `c2`, space nodes and time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_7
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and no
!   coefficient
!
! Returns the space time force vector of the test functions.
! The argument `term1` selects which derivative the test functions carry.
! The function allocates `ans` with the right size.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build
! returns zeros.
! @endnote
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVector_test_1.F90)
!   for `term1` equal to `NONE`, `t` and `x`
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector8(test, term1) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector8
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and no
!   coefficient, without allocation
!
! Computes the space time force vector of the test functions.
! Writes it into the existing array `ans`.
! The argument `term1` selects which derivative the test functions carry.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build sets
! `nrow` and `ncol`, and treats the force vector as zero.
! @endnote
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVector_test_1.F90)
!   for `term1` equal to `NONE`, `t` and `x`
! - [test 10](|base|STForceVector/examples/STForceVector_test_10.F90)
!   for an unsupported `term1`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_8(test, term1, ans, nrow, ncol, &
                                             scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_8
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and a scalar
!   coefficient
!
! Returns the space time force vector for a scalar coefficient `c`.
! The argument `term1` selects which derivative the test functions carry.
! The function allocates `ans` with the right size.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build
! returns zeros.
! @endnote
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
!   for `term1` equal to `NONE`, `t` and `x`
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector9(test, term1, c, crank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank of `c`, scalar
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector9
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and a scalar
!   coefficient, without allocation
!
! Computes the space time force vector for a scalar coefficient `c`.
! Writes it into the existing array `ans`.
! The argument `term1` selects which derivative the test functions carry.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build sets
! `nrow` and `ncol`, and treats the force vector as zero.
! @endnote
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
!   for `term1` equal to `NONE`, `t` and `x`
! - [test 10](|base|STForceVector/examples/STForceVector_test_10.F90)
!   for an unsupported `term1`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_9( &
    test, term1, c, crank, ans, nrow, ncol, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank of `c`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_9
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and a vector
!   coefficient
!
! Returns the space time force vector for a vector coefficient `c`.
! The argument `term1` selects which derivative the test functions carry.
! The function allocates `ans` with the right size.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build
! returns zeros.
! @endnote
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{i} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 3](|base|STForceVector/examples/STForceVector_test_3.F90)
!   for `term1` equal to `NONE`, `t` and `x`
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector10(test, term1, c, crank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! space time force vector
    !! first index: component of `c`
    !! second index: space node
    !! third index: time node
  END FUNCTION obj_STForceVector10
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and a vector
!   coefficient, without allocation
!
! Computes the space time force vector for a vector coefficient `c`.
! Writes it into the existing array `ans`.
! The argument `term1` selects which derivative the test functions carry.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`. It sets `dim1`,
! `dim2` and `dim3`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build sets
! `dim1`, `dim2` and `dim3`, and treats the force vector as zero.
! @endnote
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{i} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 3](|base|STForceVector/examples/STForceVector_test_3.F90)
!   for `term1` equal to `NONE`, `t` and `x`
! - [test 10](|base|STForceVector/examples/STForceVector_test_10.F90)
!   for an unsupported `term1`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_10( &
    test, term1, c, crank, ans, dim1, dim2, dim3, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of components of `c`, space nodes and time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_10
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and a matrix
!   coefficient
!
! Returns the space time force vector for a matrix coefficient `c`.
! The argument `term1` selects which derivative the test functions carry.
! The function allocates `ans` with the right size.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build
! returns zeros.
! @endnote
!
! @note
! `c` can have at most 3 rows and 3 columns.
! @endnote
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{ij} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!   for `term1` equal to `NONE`, `t` and `x`
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector11(test, term1, c, crank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableMatrix_), INTENT(IN) :: crank
    !! rank of `c`, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space time force vector
    !! first index: row of `c`
    !! second index: column of `c`
    !! third index: space node
    !! fourth index: time node
  END FUNCTION obj_STForceVector11
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and a matrix
!   coefficient, without allocation
!
! Computes the space time force vector for a matrix coefficient `c`.
! Writes it into the existing array `ans`.
! The argument `term1` selects which derivative the test functions carry.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! It sets `dim1` to `dim4`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build sets
! `dim1` to `dim4`, and treats the force vector as zero.
! @endnote
!
! @note
! `c` can have at most 3 rows and 3 columns.
! @endnote
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{ij} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!   for `term1` equal to `NONE`, `t` and `x`
! - [test 10](|base|STForceVector/examples/STForceVector_test_10.F90)
!   for an unsupported `term1`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_11( &
    test, term1, c, crank, ans, dim1, dim2, dim3, dim4, scale, &
    addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableMatrix_), INTENT(IN) :: crank
    !! rank of `c`, matrix
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! number of rows of `c`, number of columns of `c`,
    !! number of space nodes, number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_11
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and two scalar
!   coefficients
!
! Returns the space time force vector for two scalar coefficients `c1`
! and `c2`. The argument `term1` selects which derivative the test
! functions carry. The function allocates `ans` with the right size.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build
! returns zeros.
! @endnote
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c_{1} c_{2} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
!   for `term1` equal to `NONE`, `t` and `x`
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector12( &
    test, term1, c1, c1rank, c2, c2rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! first scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! second scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector12
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term and two scalar
!   coefficients, without allocation
!
! Computes the space time force vector for two scalar coefficients `c1`
! and `c2`. Writes it into the existing array `ans`.
! The argument `term1` selects which derivative the test functions carry.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build sets
! `nrow` and `ncol`, and treats the force vector as zero.
! @endnote
!
! Formula:
!   $$ F(I,a)=\int \int N^{I} T_{a} c_{1} c_{2} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVector_test_2.F90)
!   for `term1` equal to `NONE`, `t` and `x`
! - [test 10](|base|STForceVector/examples/STForceVector_test_10.F90)
!   for an unsupported `term1`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_12( &
    test, term1, c1, c1rank, c2, c2rank, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! first scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! second scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_12
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term, a scalar and a
!   vector coefficient
!
! Returns the space time force vector for a scalar coefficient `c1` and
! a vector coefficient `c2`. The argument `term1` selects which
! derivative the test functions carry. The function allocates `ans` with
! the right size.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build
! returns zeros.
! @endnote
!
! @note
! `c2` can have at most 3 components.
! @endnote
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,i} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 3](|base|STForceVector/examples/STForceVector_test_3.F90)
!   for `term1` equal to `NONE`, `t` and `x`
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector13( &
    test, term1, c1, c1rank, c2, c2rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! space time force vector
    !! first index: component of `c2`
    !! second index: space node
    !! third index: time node
  END FUNCTION obj_STForceVector13
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term, a scalar and a
!   vector coefficient, without allocation
!
! Computes the space time force vector for a scalar coefficient `c1` and
! a vector coefficient `c2`. Writes it into the existing array `ans`.
! The argument `term1` selects which derivative the test functions carry.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`. It sets `dim1`,
! `dim2` and `dim3`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build sets
! `dim1`, `dim2` and `dim3`, and treats the force vector as zero.
! @endnote
!
! @note
! `c2` can have at most 3 components.
! @endnote
!
! Formula:
!   $$ F(i,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,i} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 3](|base|STForceVector/examples/STForceVector_test_3.F90)
!   for `term1` equal to `NONE`, `t` and `x`
! - [test 10](|base|STForceVector/examples/STForceVector_test_10.F90)
!   for an unsupported `term1`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_13( &
    test, term1, c1, c1rank, c2, c2rank, ans, dim1, dim2, dim3, scale, &
    addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of components of `c2`, number of space nodes,
    !! number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_13
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term, a scalar and a
!   matrix coefficient
!
! Returns the space time force vector for a scalar coefficient `c1` and
! a matrix coefficient `c2`. The argument `term1` selects which
! derivative the test functions carry. The function allocates `ans` with
! the right size.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build
! returns zeros.
! @endnote
!
! @note
! `c2` can have at most 3 rows and 3 columns.
! @endnote
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,ij} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!   for `term1` equal to `NONE`, `t` and `x`
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector14( &
    test, term1, c1, c1rank, c2, c2rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank of `c2`, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space time force vector
    !! first index: row of `c2`
    !! second index: column of `c2`
    !! third index: space node
    !! fourth index: time node
  END FUNCTION obj_STForceVector14
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector with a derivative term, a scalar and a
!   matrix coefficient, without allocation
!
! Computes the space time force vector for a scalar coefficient `c1` and
! a matrix coefficient `c2`. Writes it into the existing array `ans`.
! The argument `term1` selects which derivative the test functions carry.
!
! The values of `term1` are the components of `TypeDerivativeTerm`.
!
! - `TypeDerivativeTerm%NONE` uses `N^I T_a`.
! - `TypeDerivativeTerm%t` uses `N^I` times the time derivative of `T_a`.
! - `TypeDerivativeTerm%x`, `%y` and `%z` use the space derivative of
!   `N^I` in that direction, times `T_a`.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! It sets `dim1` to `dim4`. The array `ans` must be large enough.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! Other values of `term1`, such as `TypeDerivativeTerm%xAll`, are not
! supported. A debug build stops with `ERROR STOP`. A release build sets
! `dim1` to `dim4`, and treats the force vector as zero.
! @endnote
!
! @note
! `c2` can have at most 3 rows and 3 columns.
! @endnote
!
! Formula:
!   $$ F(i,j,I,a)=\int \int N^{I} T_{a} c_{1} c_{2,ij} \, ds \, dt $$
!   for `term1 = TypeDerivativeTerm%NONE`.
!
! Examples
!
! - [test 4](|base|STForceVector/examples/STForceVector_test_4.F90)
!   for `term1` equal to `NONE`, `t` and `x`
! - [test 10](|base|STForceVector/examples/STForceVector_test_10.F90)
!   for an unsupported `term1`
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_14( &
    test, term1, c1, c1rank, c2, c2rank, ans, dim1, dim2, dim3, dim4, &
    scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative term, a component of `TypeDerivativeTerm`
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank of `c2`, matrix
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! number of rows of `c2`, number of columns of `c2`,
    !! number of space nodes, number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_14
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for the projection of the test
!   function derivative on a vector coefficient
!
! Returns the space time force vector of the derivative of the test
! function along a vector coefficient `c`. The function allocates `ans`
! with the right size.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The function integrates this matrix over space and
! time.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c`. Any string gives
! the same result.
! @endnote
!
! @note
! The size of `c` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{Ia}=\int \int \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_i \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector15(test, projection, c, crank) &
    RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable to project on
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector15
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for the projection of the test
!   function derivative on a vector coefficient, without allocation
!
! Computes the space time force vector of the derivative of the test
! function along a vector coefficient `c`. Writes it into the existing
! array `ans`.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The routine integrates this matrix over space and
! time. The work array `temp` holds the matrix at one point.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol` to the number of space nodes and time nodes. The arrays `ans`
! and `temp` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c`. Any string gives
! the same result.
! @endnote
!
! @note
! The size of `c` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{Ia}=\int \int \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_i \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_15( &
    test, projection, c, crank, ans, nrow, ncol, temp, scale, &
    addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable to project on
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), INTENT(INOUT) :: temp(:, :)
    !! work array for the projection at one quadrature point
    !! size at least `nrow` by `ncol`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_15
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a scalar coefficient
!
! Returns the space time force vector of the derivative of the test
! function along the vector `c1`, multiplied by the scalar `c2`. The
! function allocates `ans` with the right size.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The function multiplies it by `c2` and integrates it
! over space and time.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{Ia}=\int \int c_2 \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector16( &
    test, projection, c1, c1rank, c2, c2rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector16
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a scalar coefficient,
!   without allocation
!
! Computes the space time force vector of the derivative of the test
! function along the vector `c1`, multiplied by the scalar `c2`. Writes
! it into the existing array `ans`.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The routine multiplies it by `c2` and integrates it
! over space and time. The work array `temp` holds the matrix at one
! point.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol` to the number of space nodes and time nodes. The arrays `ans`
! and `temp` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{Ia}=\int \int c_2 \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_16( &
    test, projection, c1, c1rank, c2, c2rank, ans, nrow, ncol, temp, &
    scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), INTENT(INOUT) :: temp(:, :)
    !! work array for the projection at one quadrature point
    !! size at least `nrow` by `ncol`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_16
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a vector coefficient
!
! Returns the space time force vector of the derivative of the test
! function along the vector `c1`, multiplied by the vector `c2`. The
! function allocates `ans` with the right size.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The function takes its outer product with `c2` and
! integrates the result over space and time.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{kIa}=\int \int c_{2,k} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector17( &
    test, projection, c1, c1rank, c2, c2rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable, multiplies the projection,
    !! at most 3 components (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! space time force vector
    !! first index: component of `c2`
    !! second index: space node
    !! third index: time node
  END FUNCTION obj_STForceVector17
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a vector coefficient,
!   without allocation
!
! Computes the space time force vector of the derivative of the test
! function along the vector `c1`, multiplied by the vector `c2`. Writes
! it into the existing array `ans`.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The routine takes its outer product with `c2` and
! integrates the result over space and time. The work array `temp`
! holds the matrix at one point.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`. It sets `dim1`
! to the size of `c2`, `dim2` to the number of space nodes and `dim3` to
! the number of time nodes. The arrays `ans` and `temp` must be at least
! that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{kIa}=\int \int c_{2,k} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_17( &
    test, projection, c1, c1rank, c2, c2rank, ans, dim1, dim2, dim3, temp, &
    scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable, multiplies the projection,
    !! at most 3 components (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! size of `c2`, number of space nodes, number of time nodes
    REAL(DFP), INTENT(INOUT) :: temp(:, :)
    !! work array for the projection at one quadrature point
    !! size at least `dim2` by `dim3`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_17
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a matrix coefficient
!
! Returns the space time force vector of the derivative of the test
! function along the vector `c1`, multiplied by the matrix `c2`. The
! function allocates `ans` with the right size.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The function takes its outer product with `c2` and
! integrates the result over space and time.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{klIa}=\int \int c_{2,kl} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector18( &
    test, projection, c1, c1rank, c2, c2rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix finite element variable, multiplies the projection,
    !! at most 3 rows and 3 columns (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank of `c2`, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space time force vector
    !! first and second index: row and column of `c2`
    !! third index: space node
    !! fourth index: time node
  END FUNCTION obj_STForceVector18
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a matrix coefficient,
!   without allocation
!
! Computes the space time force vector of the derivative of the test
! function along the vector `c1`, multiplied by the matrix `c2`. Writes
! it into the existing array `ans`.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The routine takes its outer product with `c2` and
! integrates the result over space and time. The work array `temp`
! holds the matrix at one point.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! It sets `dim1` and `dim2` to the rows and columns of `c2`.
! It sets `dim3` to the number of space nodes.
! It sets `dim4` to the number of time nodes.
! The arrays `ans` and `temp` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{klIa}=\int \int c_{2,kl} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_18( &
    test, projection, c1, c1rank, c2, c2rank, ans, dim1, dim2, dim3, dim4, &
    temp, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! matrix finite element variable, multiplies the projection,
    !! at most 3 rows and 3 columns (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank of `c2`, matrix
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! rows and columns of `c2`, number of space nodes, number of
    !! time nodes
    REAL(DFP), INTENT(INOUT) :: temp(:, :)
    !! work array for the projection at one quadrature point
    !! size at least `dim3` by `dim4`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_18
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times two scalar coefficients
!
! Returns the space time force vector of the derivative of the test
! function along the vector `c1`. The scalars `c2` and `c3` multiply it.
! The function allocates `ans` with the right size.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The function multiplies it by `c2` and `c3` and
! integrates it over space and time.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{Ia}=\int \int c_2 c_3 \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector19( &
    test, projection, c1, c1rank, c2, c2rank, c3, c3rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c3
    !! scalar finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    TYPE(FEVariableScalar_), INTENT(IN) :: c3rank
    !! rank of `c3`, scalar
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! space time force vector
    !! first index: space node
    !! second index: time node
  END FUNCTION obj_STForceVector19
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times two scalar coefficients,
!   without allocation
!
! Computes the space time force vector of the derivative of the test
! function along the vector `c1`. The scalars `c2` and `c3` multiply it.
! The routine writes the result into the existing array `ans`.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The routine multiplies it by `c2` and `c3` and
! integrates it over space and time. The work array `temp` holds the
! matrix at one point.
!
! The routine writes only `ans(1:nrow, 1:ncol)`. It sets `nrow` and
! `ncol` to the number of space nodes and time nodes. The arrays `ans`
! and `temp` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{Ia}=\int \int c_2 c_3 \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_19( &
    test, projection, c1, c1rank, c2, c2rank, c3, c3rank, ans, nrow, ncol, &
    temp, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c3
    !! scalar finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    TYPE(FEVariableScalar_), INTENT(IN) :: c3rank
    !! rank of `c3`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), INTENT(INOUT) :: temp(:, :)
    !! work array for the projection at one quadrature point
    !! size at least `nrow` by `ncol`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_19
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a scalar and a vector
!   coefficient
!
! Returns the space time force vector of the derivative of the test
! function along the vector `c1`. The scalar `c2` multiplies it.
! The vector `c3` gives the first index of the result.
! The function allocates `ans` with the right size.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The function multiplies it by `c2`, takes its outer
! product with `c3` and integrates the result over space and time.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{kIa}=\int \int c_2 c_{3,k} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector20( &
    test, projection, c1, c1rank, c2, c2rank, c3, c3rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c3
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    TYPE(FEVariableVector_), INTENT(IN) :: c3rank
    !! rank of `c3`, vector
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! space time force vector
    !! first index: component of `c3`
    !! second index: space node
    !! third index: time node
  END FUNCTION obj_STForceVector20
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a scalar and a vector
!   coefficient, without allocation
!
! Computes the space time force vector of the derivative of the test
! function along the vector `c1`. The scalar `c2` multiplies it.
! The vector `c3` gives the first index of the result.
! The routine writes the result into the existing array `ans`.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The routine multiplies it by `c2`, takes its outer
! product with `c3` and integrates the result over space and time. The
! work array `temp` holds the matrix at one point.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`. It sets `dim1`
! to the size of `c3`, `dim2` to the number of space nodes and `dim3` to
! the number of time nodes. The arrays `ans` and `temp` must be at least
! that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Debug builds raise an error otherwise.
! @endnote
!
! Formula:
!   $$ F_{kIa}=\int \int c_2 c_{3,k} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_20( &
    test, projection, c1, c1rank, c2, c2rank, c3, c3rank, ans, &
    dim1, dim2, dim3, temp, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c3
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    TYPE(FEVariableVector_), INTENT(IN) :: c3rank
    !! rank of `c3`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! size of `c3`, number of space nodes, number of time nodes
    REAL(DFP), INTENT(INOUT) :: temp(:, :)
    !! work array for the projection at one quadrature point
    !! size at least `dim2` by `dim3`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_20
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a scalar and a matrix
!   coefficient
!
! Returns the space time force vector of the derivative of the test
! function along the vector `c1`. The scalar `c2` multiplies it.
! The matrix `c3` gives the first two indices of the result.
! The function allocates `ans` with the right size.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The function multiplies it by `c2`, takes its outer
! product with `c3` and integrates the result over space and time.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Each dimension of `c3` must be at most 3.
! @endnote
!
! Formula:
!   $$ F_{klIa}=\int \int c_2 c_{3,kl} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector
  MODULE PURE FUNCTION obj_STForceVector21( &
    test, projection, c1, c1rank, c2, c2rank, c3, c3rank) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c3
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    TYPE(FEVariableMatrix_), INTENT(IN) :: c3rank
    !! rank of `c3`, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space time force vector
    !! first and second index: row and column of `c3`
    !! third index: space node
    !! fourth index: time node
  END FUNCTION obj_STForceVector21
END INTERFACE STForceVector

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector of the derivative of the test
!   function along a vector coefficient, times a scalar and a matrix
!   coefficient, without allocation
!
! Computes the space time force vector of the derivative of the test
! function along the vector `c1`. The scalar `c2` multiplies it.
! The matrix `c3` gives the first two indices of the result.
! The routine writes the result into the existing array `ans`.
!
! At each quadrature point the derivative gives a matrix of size
! `nns` by `nnt`. The routine multiplies it by `c2`, takes its outer
! product with `c3` and integrates the result over space and time. The
! work array `temp` holds the matrix at one point.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! It sets `dim1` and `dim2` to the rows and columns of `c3`.
! It sets `dim3` to the number of space nodes.
! It sets `dim4` to the number of time nodes.
! The arrays `ans` and `temp` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! @note
! The argument `projection` only selects this form of the generic
! procedure. Its value is not used. The routine always projects
! `dNTdXt`, the space derivative of `N^I T_a`, on `c1`. Any string
! gives the same result.
! @endnote
!
! @note
! The size of `c1` at each quadrature point must be the number of space
! dimensions `nsd`. Each dimension of `c3` must be at most 3.
! @endnote
!
! Formula:
!   $$ F_{klIa}=\int \int c_2 c_{3,kl} \sum_{i=1}^{nsd}
!   \frac{\partial (N^I T_a)}{\partial x_i} c_{1,i} \, ds \, dt $$
!
! Examples
!
! - [test 6](|base|STForceVector/examples/STForceVector_test_6.F90)
!
! See also: [[STForceVector]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_21( &
    test, projection, c1, c1rank, c2, c2rank, c3, c3rank, ans, dim1, dim2, &
    dim3, dim4, temp, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time element shape data, one entry for each time
    !! quadrature point
    CHARACTER(LEN=*), INTENT(IN) :: projection
    !! selects this form of the generic procedure, value not used
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! vector finite element variable to project on
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariable_), INTENT(IN) :: c3
    !! matrix finite element variable, at most 3 rows and 3 columns
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank of `c1`, vector
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    TYPE(FEVariableMatrix_), INTENT(IN) :: c3rank
    !! rank of `c3`, matrix
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! rows and columns of `c3`, number of space nodes, number of
    !! time nodes
    REAL(DFP), INTENT(INOUT) :: temp(:, :)
    !! work array for the projection at one quadrature point
    !! size at least `dim3` by `dim4`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_21
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector without a coefficient, from separate
!   space and time shape data, without allocation
!
! Computes the space time force vector of the test functions. The
! routine writes the result into the existing array `ans`.
!
! The space test function `N` comes from `testSpace`. The time test
! function `T` comes from `testTime`. The routine integrates over space
! and time.
!
! The routine writes only `ans(1:nrow, 1:ncol)`.
! It sets `nrow` to the number of space nodes.
! It sets `ncol` to the number of time nodes.
! The array `ans` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F_{Ia}=\int \int N^I T_a \, ds \, dt $$
!
! Examples
!
! - [test 7](|base|STForceVector/examples/STForceVector_test_7.F90)
! - [test 9](|base|STForceVector/examples/STForceVector_test_9.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_22( &
    testSpace, testTime, ans, nrow, ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! test function for space
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! test function for time
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_22
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar coefficient, from
!   separate space and time shape data, without allocation
!
! Computes the space time force vector of the test functions, times the
! scalar `c`. The routine writes the result into the existing array
! `ans`.
!
! The space test function `N` comes from `testSpace`. The time test
! function `T` comes from `testTime`. The routine integrates over space
! and time.
!
! The routine writes only `ans(1:nrow, 1:ncol)`.
! It sets `nrow` to the number of space nodes.
! It sets `ncol` to the number of time nodes.
! The array `ans` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F_{Ia}=\int \int N^I T_a c \, ds \, dt $$
!
! Examples
!
! - [test 7](|base|STForceVector/examples/STForceVector_test_7.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_23( &
    testSpace, testTime, c, crank, ans, nrow, ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! test function for space
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! test function for time
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank of `c`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_23
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a vector coefficient, from
!   separate space and time shape data, without allocation
!
! Computes the space time force vector of the test functions, times the
! vector `c`. The routine writes the result into the existing array
! `ans`.
!
! The space test function `N` comes from `testSpace`. The time test
! function `T` comes from `testTime`. The routine integrates over space
! and time.
!
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`.
! It sets `dim1` to the size of `c`.
! It sets `dim2` to the number of space nodes.
! It sets `dim3` to the number of time nodes.
! The array `ans` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets the active part of `ans` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F_{iIa}=\int \int N^I T_a c_i \, ds \, dt $$
!
! Examples
!
! - [test 7](|base|STForceVector/examples/STForceVector_test_7.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_24( &
    testSpace, testTime, c, crank, ans, dim1, dim2, dim3, scale, &
    addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! test function for space
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! test function for time
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable, at most 3 components
    !! (checked in debug builds)
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! space time force vector, active part is
    !! `ans(1:dim1, 1:dim2, 1:dim3)`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! size of `c`, number of space nodes, number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_24
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for two scalar coefficients, from
!   separate space and time shape data, without allocation
!
! Computes the space time force vector of the test functions, times the
! scalars `c1` and `c2`. The routine writes the result into the existing
! array `ans`.
!
! The space test function `N` comes from `testSpace`. The time test
! function `T` comes from `testTime`. The routine integrates over space
! and time.
!
! The routine writes only `ans(1:nrow, 1:ncol)`.
! It sets `nrow` to the number of space nodes.
! It sets `ncol` to the number of time nodes.
! The array `ans` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F_{Ia}=\int \int N^I T_a c_1 c_2 \, ds \, dt $$
!
! Examples
!
! - [test 7](|base|STForceVector/examples/STForceVector_test_7.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_25( &
    testSpace, testTime, c1, c1rank, c2, c2rank, ans, &
    nrow, ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! test function in space
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! test function in time
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank of `c2`, scalar
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_25
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!                                                             STForceVector_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-06
! summary: Space time force vector for a scalar coefficient given at
!   quadrature points, without allocation
!
! Computes the space time force vector of the test functions, times the
! scalar `c`. The array `c` holds the values of the scalar at the
! quadrature points. The routine writes the result into the existing
! array `ans`.
!
! The space test function `N` comes from `testSpace`. The time test
! function `T` comes from `testTime`. The routine integrates over space
! and time.
!
! The routine writes only `ans(1:nrow, 1:ncol)`.
! It sets `nrow` to the number of space nodes.
! It sets `ncol` to the number of time nodes.
! The array `ans` must be at least that large.
!
! If `addContribution` is true, the routine adds to `ans`. Otherwise it
! first sets `ans(1:nrow, 1:ncol)` to zero. The routine multiplies
! the result by `scale`, which is 1 by default.
!
! Formula:
!   $$ F_{Ia}=\int \int N^I T_a c \, ds \, dt $$
!
! Examples
!
! - [test 7](|base|STForceVector/examples/STForceVector_test_7.F90)
! - [test 9](|base|STForceVector/examples/STForceVector_test_9.F90)
!
! See also: [[STForceVector_]]

INTERFACE STForceVector_
  MODULE PURE SUBROUTINE obj_STForceVector_26( &
    testSpace, testTime, c, ans, nrow, ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! test function for space
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! test function for time
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! scalar at the quadrature points
    !! first index: space quadrature point
    !! second index: time quadrature point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time force vector, active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE obj_STForceVector_26
END INTERFACE STForceVector_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE STForceVector_Method

