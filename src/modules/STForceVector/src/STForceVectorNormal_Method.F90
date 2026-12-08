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

MODULE STForceVectorNormal_Method
USE GlobalData, ONLY: DFP, I4B, LGT
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: STElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableVector_
USE BaseType, ONLY: FEVariableMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a constant vector,
!   from separate space and time shape data
!
! Computes the space time force vector of the normal component of the
! constant vector `c`. The routine writes the result into `ans`.
!
! The space test function `N` and the normal `n` come from `testSpace`.
! The time test function `T` comes from `testTime`. The routine
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, (\mathbf{c} \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_1( &
    testSpace, testTime, c, ans, nrow, ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! shape data for space, holds the normal
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! shape data for time
    REAL(DFP), INTENT(IN) :: c(:)
    !! constant vector, needs at least `testSpace%nsd` entries
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_1
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a constant vector,
!   from space time shape data
!
! Computes the space time force vector of the normal component of the
! constant vector `c`. The routine writes the result into `ans`.
!
! The array `test` holds one entry for each time quadrature point. The
! entries give the test functions and the normal `n`. The routine
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, (\mathbf{c} \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_2( &
    test, c, ans, nrow, ncol, scale, addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time shape data, one entry for each time quadrature point
    REAL(DFP), INTENT(IN) :: c(:)
    !! constant vector, needs at least `test(1)%nsd` entries
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_2
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                      STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a vector finite element
!   variable, from separate space and time shape data
!
! Computes the space time force vector of the normal component of the
! vector `c`. The routine writes the result into `ans`.
!
! The space test function `N` and the normal `n` come from `testSpace`.
! The time test function `T` comes from `testTime`. The routine takes
! the value of `c` at each space and time quadrature point. It
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, (\mathbf{c} \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_3( &
    testSpace, testTime, c, crank, ans, nrow, ncol, scale, addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! shape data for space, holds the normal
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! shape data for time
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_3
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                      STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a vector finite element
!   variable, from space time shape data
!
! Computes the space time force vector of the normal component of the
! vector `c`. The routine writes the result into `ans`.
!
! The array `test` holds one entry for each time quadrature point. The
! entries give the test functions and the normal `n`. The routine takes
! the value of `c` at each space and time quadrature point. It
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, (\mathbf{c} \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_4( &
    test, c, crank, ans, nrow, ncol, scale, addContribution)
    CLASS(STElemShapeData_), INTENT(IN) :: test(:)
    !! space time shape data, one entry for each time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_4
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                        STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a scalar finite element
!   variable times a constant vector, from separate space and time data
!
! Computes the space time force vector of the normal component of the
! constant vector `c2`, weighted by the scalar variable `c1`.
! The routine writes the result into `ans`.
!
! The space test function `N` and the normal `n` come from `testSpace`.
! The time test function `T` comes from `testTime`. The routine takes
! the value of `c1` at each space and time quadrature point. It
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, c_1 \, (\mathbf{c}_2 \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_5( &
    testSpace, testTime, c1, c1rank, c2, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! shape data for space, holds the normal
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! shape data for time
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    REAL(DFP), INTENT(IN) :: c2(:)
    !! constant vector, needs at least `testSpace%nsd` entries
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_5
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a scalar finite element
!   variable times a constant vector, from space time shape data
!
! Computes the space time force vector of the normal component of the
! constant vector `c2`, weighted by the scalar variable `c1`.
! The routine writes the result into `ans`.
!
! The array `test` holds one entry for each time quadrature point. The
! entries give the test functions and the normal `n`. The routine takes
! the value of `c1` at each space and time quadrature point. It
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, c_1 \, (\mathbf{c}_2 \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_6( &
    test, c1, c1rank, c2, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(STElemShapeData_), INTENT(IN) :: test(:)
    !! space time shape data, one entry for each time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    REAL(DFP), INTENT(IN) :: c2(:)
    !! constant vector, needs at least `test(1)%nsd` entries
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_6
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a scalar and a vector
!   finite element variable, from separate space and time shape data
!
! Computes the space time force vector of the normal component of the
! vector variable `c2`, weighted by the scalar variable `c1`.
! The routine writes the result into `ans`.
!
! The space test function `N` and the normal `n` come from `testSpace`.
! The time test function `T` comes from `testTime`. The routine takes
! the values of `c1` and `c2` at each space and time quadrature point.
! It integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, c_1 \, (\mathbf{c}_2 \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_7( &
    testSpace, testTime, c1, c1rank, c2, c2rank, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! shape data for space, holds the normal
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! shape data for time
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_7
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a scalar and a vector
!   finite element variable, from space time shape data
!
! Computes the space time force vector of the normal component of the
! vector variable `c2`, weighted by the scalar variable `c1`.
! The routine writes the result into `ans`.
!
! The array `test` holds one entry for each time quadrature point. The
! entries give the test functions and the normal `n`. The routine takes
! the values of `c1` and `c2` at each space and time quadrature point.
! It integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, c_1 \, (\mathbf{c}_2 \cdot \mathbf{n})
!   \, ds \, dt $$
!
! Examples
!
! - [test 1](|base|STForceVector/examples/STForceVectorNormal_test_1.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_8( &
    test, c1, c1rank, c2, c2rank, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(STElemShapeData_), INTENT(IN) :: test(:)
    !! space time shape data, one entry for each time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar finite element variable
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank of `c1`, scalar
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_8
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                        STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a matrix finite element
!   variable times a constant vector, from separate space and time data
!
! Computes the space time force vector of the normal component of the
! vector `K c2`. Here `K` is the matrix variable `c1`, and `c2` is a
! constant vector. The routine writes the result into `ans`.
!
! The space test function `N` and the normal `n` come from `testSpace`.
! The time test function `T` comes from `testTime`. The routine takes
! the value of `K` at each space and time quadrature point. It
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, \mathbf{n} \cdot
!   (\mathbf{K} \mathbf{c}_2) \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVectorNormal_test_2.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_9( &
    testSpace, testTime, c1, c1rank, c2, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! shape data for space, holds the normal
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! shape data for time
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! matrix finite element variable, `K`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank of `c1`, matrix
    REAL(DFP), INTENT(IN) :: c2(:)
    !! constant vector, needs at least as many entries as `K` has columns
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_9
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a matrix finite element
!   variable times a constant vector, from space time shape data
!
! Computes the space time force vector of the normal component of the
! vector `K c2`. Here `K` is the matrix variable `c1`, and `c2` is a
! constant vector. The routine writes the result into `ans`.
!
! The array `test` holds one entry for each time quadrature point. The
! entries give the test functions and the normal `n`. The routine takes
! the value of `K` at each space and time quadrature point. It
! integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, \mathbf{n} \cdot
!   (\mathbf{K} \mathbf{c}_2) \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVectorNormal_test_2.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_10( &
    test, c1, c1rank, c2, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time shape data, one entry for each time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! matrix finite element variable, `K`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank of `c1`, matrix
    REAL(DFP), INTENT(IN) :: c2(:)
    !! constant vector, needs at least as many entries as `K` has columns
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_10
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a matrix and a vector
!   finite element variable, from separate space and time shape data
!
! Computes the space time force vector of the normal component of the
! vector `K c2`. Here `K` is the matrix variable `c1`, and `c2` is a
! vector variable. The routine writes the result into `ans`.
!
! The space test function `N` and the normal `n` come from `testSpace`.
! The time test function `T` comes from `testTime`. The routine takes
! the values of `K` and `c2` at each space and time quadrature point.
! It integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, \mathbf{n} \cdot
!   (\mathbf{K} \mathbf{c}_2) \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVectorNormal_test_2.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_11( &
    testSpace, testTime, c1, c1rank, c2, c2rank, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(ElemshapeData_), INTENT(IN) :: testSpace
    !! shape data for space, holds the normal
    CLASS(ElemshapeData_), INTENT(IN) :: testTime
    !! shape data for time
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! matrix finite element variable, `K`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank of `c1`, matrix
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_11
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!                                                       STForceVectorNormal_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-21
! summary: Space time normal force vector for a matrix and a vector
!   finite element variable, from space time shape data
!
! Computes the space time force vector of the normal component of the
! vector `K c2`. Here `K` is the matrix variable `c1`, and `c2` is a
! vector variable. The routine writes the result into `ans`.
!
! The array `test` holds one entry for each time quadrature point. The
! entries give the test functions and the normal `n`. The routine takes
! the values of `K` and `c2` at each space and time quadrature point.
! It integrates over the boundary in space and over time.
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
!   $$ F_{Ia}=\int \int N^I T_a \, \mathbf{n} \cdot
!   (\mathbf{K} \mathbf{c}_2) \, ds \, dt $$
!
! Examples
!
! - [test 2](|base|STForceVector/examples/STForceVectorNormal_test_2.F90)
!
! See also: [[STForceVectorNormal_]]

INTERFACE STForceVectorNormal_
  MODULE SUBROUTINE STForceVectorNormal_12( &
    test, c1, c1rank, c2, c2rank, ans, nrow, ncol, scale, &
    addContribution)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space time shape data, one entry for each time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! matrix finite element variable, `K`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank of `c1`, matrix
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector finite element variable
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank of `c2`, vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space time normal force vector, active part is
    !! `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of space nodes and number of time nodes
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if true, add to `ans`; default false
  END SUBROUTINE STForceVectorNormal_12
END INTERFACE STForceVectorNormal_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE STForceVectorNormal_Method
