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
! date: 6 March 2021
! summary: This module contains method to construct finite element matrices

MODULE STMassMatrix_Method
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableMatrix_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableVector_
USE BaseType, ONLY: STElemshapeData_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: STMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 6 March 2021
! summary: Space-time mass matrix with unit coefficient
!
! Returns the element space-time mass matrix of the integrand
! `test * trial`, with no coefficient.
!
! `test` and `trial` hold the space-time shape data of the element.
! Each entry belongs to one time quadrature point.
!
! `term1` and `term2` choose the time derivative of the test and the
! trial function. Use `del_t` for the time derivative and `del_none`
! for the function itself.
!
! The result `ans(:, :, a, b)` is the space matrix for the `a`-th test
! and `b`-th trial time basis function.
!
! If `opt` is present, the routine puts `opt` copies of each space
! block along the diagonal. This suits a vector field with `opt`
! components.
!
! @note
! `term1` and `term2` must be `del_t` or `del_none`. For any other
! value, a debug build stops with an error. A release build returns a
! zero-size array.
! @endnote
!
! @note
! `test` and `trial` must use the same time and space quadrature points.
! A debug build stops with an error if the number of points differs.
! @endnote
!
! Examples
!
! - [test 1](|base|STMassMatrix/examples/STMassMatrix_test_1.F90)
! - [test 8](|base|STMassMatrix/examples/STMassMatrix_test_8.F90)
! - [test 9](|base|STMassMatrix/examples/STMassMatrix_test_9.F90)
!
! See also: [[STMassMatrix_Method:mat4_STMassMatrix_2]]

INTERFACE STMassMatrix
  MODULE PURE FUNCTION mat4_STMassMatrix_1(test, trial, term1, term2, opt) &
    & RESULT(Ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    INTEGER(I4B), INTENT(IN) :: term1
    !! time derivative of the test function, `del_t` or `del_none`
    INTEGER(I4B), INTENT(IN) :: term2
    !! time derivative of the trial function, `del_t` or `del_none`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies of each space block, `ncopy`
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time mass matrix
  END FUNCTION mat4_STMassMatrix_1
END INTERFACE STMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 6 March 2021
! summary: Space-time mass matrix with a scalar coefficient
!
! Returns the element space-time mass matrix of the integrand
! `rho * test * trial`, where `rho` is a scalar variable.
!
! `term1` and `term2` choose the time derivative of the test and the
! trial function. Use `del_t` for the time derivative and `del_none`
! for the function itself.
!
! The result `ans(:, :, a, b)` is the space matrix for the `a`-th test
! and `b`-th trial time basis function.
!
! If `opt` is present, the routine puts `opt` copies of each space
! block along the diagonal.
!
! @note
! `rhorank` is not read. Its type only selects this scalar version.
! @endnote
!
! @note
! `term1` and `term2` must be `del_t` or `del_none`. For any other
! value, a debug build stops with an error. A release build returns a
! zero-size array.
! @endnote
!
! @note
! `test` and `trial` must use the same time and space quadrature points.
! A debug build stops with an error if the number of points differs.
! @endnote
!
! Examples
!
! - [test 2](|base|STMassMatrix/examples/STMassMatrix_test_2.F90)
! - [test 8](|base|STMassMatrix/examples/STMassMatrix_test_8.F90)
! - [test 9](|base|STMassMatrix/examples/STMassMatrix_test_9.F90)
!
! See also: [[STMassMatrix_Method:mat4_STMassMatrix_1]]

INTERFACE STMassMatrix
  MODULE PURE FUNCTION mat4_STMassMatrix_2(test, trial, term1, term2, &
    & rho, rhorank, opt) RESULT(Ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    INTEGER(I4B), INTENT(IN) :: term1
    !! time derivative of the test function, `del_t` or `del_none`
    INTEGER(I4B), INTENT(IN) :: term2
    !! time derivative of the trial function, `del_t` or `del_none`
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! scalar coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: rhorank
    !! rank marker, scalar
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies of each space block, `ncopy`
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time mass matrix
  END FUNCTION mat4_STMassMatrix_2
END INTERFACE STMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 6 March 2021
! summary: Space-time mass matrix with a vector coefficient
!
! Returns the element space-time mass matrix of the integrand
! `test * K * trial`. `K` is a matrix made from the vector `rho`.
! `opt` chooses how the routine makes `K` from `rho`.
!
! `term1` and `term2` choose the time derivative of the test and the
! trial function. Use `del_t` for the time derivative and `del_none`
! for the function itself.
!
! The result `ans(:, :, a, b)` is the space matrix for the `a`-th test
! and `b`-th trial time basis function.
!
! The values of `opt` are:
!
! 1. `K` is a column, `rho` times a unit row of size one.
! 2. `K` is a row, a unit column of size one times `rho`.
! 3. `K` is the diagonal matrix with `rho` on its diagonal.
! 4. `K` is the outer product of `rho` with itself.
!
! @note
! `rhorank` is not read. Its type only selects this vector version.
! @endnote
!
! @note
! `term1` and `term2` must be `del_t` or `del_none`, and `opt` must be
! 1, 2, 3 or 4. For any other value, a debug build stops with an error.
! A release build returns a zero-size array.
! @endnote
!
! @note
! `test` and `trial` must use the same time and space quadrature points.
! A debug build stops with an error if the number of points differs.
! @endnote
!
! Examples
!
! - [test 3](|base|STMassMatrix/examples/STMassMatrix_test_3.F90)
! - [test 8](|base|STMassMatrix/examples/STMassMatrix_test_8.F90)
! - [test 9](|base|STMassMatrix/examples/STMassMatrix_test_9.F90)
!
! See also: [[STMassMatrix_Method:mat4_STMassMatrix_2]]

INTERFACE STMassMatrix
  MODULE PURE FUNCTION mat4_STMassMatrix_3(test, trial, term1, term2, &
    & rho, rhorank, opt) RESULT(Ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    INTEGER(I4B), INTENT(IN) :: term1
    !! time derivative of the test function, `del_t` or `del_none`
    INTEGER(I4B), INTENT(IN) :: term2
    !! time derivative of the trial function, `del_t` or `del_none`
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! vector coefficient
    TYPE(FEVariableVector_), INTENT(IN) :: rhorank
    !! rank marker, vector
    INTEGER(I4B), INTENT(IN) :: opt
    !! shape of `K`, 1, 2, 3 or 4
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time mass matrix
  END FUNCTION mat4_STMassMatrix_3
END INTERFACE STMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 6 March 2021
! summary: Space-time mass matrix with a matrix coefficient
!
! Returns the element space-time mass matrix of the integrand
! `test * rho * trial`, where `rho` is a matrix variable.
!
! `term1` and `term2` choose the time derivative of the test and the
! trial function. Use `del_t` for the time derivative and `del_none`
! for the function itself.
!
! The result `ans(:, :, a, b)` is the space matrix for the `a`-th test
! and `b`-th trial time basis function.
!
! @note
! `rhorank` is not read. Its type only selects this matrix version.
! @endnote
!
! @note
! `term1` and `term2` must be `del_t` or `del_none`. For any other
! value, a debug build stops with an error. A release build returns a
! zero-size array.
! @endnote
!
! @note
! `test` and `trial` must use the same time and space quadrature points.
! A debug build stops with an error if the number of points differs.
! @endnote
!
! Examples
!
! - [test 4](|base|STMassMatrix/examples/STMassMatrix_test_4.F90)
! - [test 8](|base|STMassMatrix/examples/STMassMatrix_test_8.F90)
! - [test 9](|base|STMassMatrix/examples/STMassMatrix_test_9.F90)
!
! See also: [[STMassMatrix_Method:mat4_STMassMatrix_3]]

INTERFACE STMassMatrix
  MODULE PURE FUNCTION mat4_STMassMatrix_4(test, trial, term1, term2, &
    & rho, rhorank) RESULT(Ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    INTEGER(I4B), INTENT(IN) :: term1
    !! time derivative of the test function, `del_t` or `del_none`
    INTEGER(I4B), INTENT(IN) :: term2
    !! time derivative of the trial function, `del_t` or `del_none`
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! matrix coefficient
    TYPE(FEVariableMatrix_), INTENT(IN) :: rhorank
    !! rank marker, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time mass matrix
  END FUNCTION mat4_STMassMatrix_4
END INTERFACE STMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 6 March 2021
! summary: Space-time mass matrix with two scalar coefficients
!
! Returns the element space-time mass matrix of the integrand
! `c1 * c2 * test * trial`, where `c1` and `c2` are scalar variables.
!
! `term1` and `term2` choose the time derivative of the test and the
! trial function. Use `del_t` for the time derivative and `del_none`
! for the function itself.
!
! The result `ans(:, :, a, b)` is the space matrix for the `a`-th test
! and `b`-th trial time basis function.
!
! If `opt` is present, the routine puts `opt` copies of each space
! block along the diagonal.
!
! @note
! `c1rank` and `c2rank` are not read. Their types only select this
! version.
! @endnote
!
! @note
! `term1` and `term2` must be `del_t` or `del_none`. For any other
! value, a debug build stops with an error. A release build returns a
! zero-size array.
! @endnote
!
! @note
! `test` and `trial` must use the same time and space quadrature points.
! A debug build stops with an error if the number of points differs.
! @endnote
!
! Examples
!
! - [test 5](|base|STMassMatrix/examples/STMassMatrix_test_5.F90)
! - [test 8](|base|STMassMatrix/examples/STMassMatrix_test_8.F90)
! - [test 9](|base|STMassMatrix/examples/STMassMatrix_test_9.F90)
!
! See also: [[STMassMatrix_Method:mat4_STMassMatrix_2]]

INTERFACE STMassMatrix
  MODULE PURE FUNCTION mat4_STMassMatrix_5(test, trial, term1, term2, &
      & c1, c1rank, c2, c2rank, opt) RESULT(Ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    INTEGER(I4B), INTENT(IN) :: term1
    !! time derivative of the test function, `del_t` or `del_none`
    INTEGER(I4B), INTENT(IN) :: term2
    !! time derivative of the trial function, `del_t` or `del_none`
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first scalar coefficient
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second scalar coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank marker of `c1`, scalar
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank marker of `c2`, scalar
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies of each space block, `ncopy`
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time mass matrix
  END FUNCTION mat4_STMassMatrix_5
END INTERFACE STMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 6 March 2021
! summary: Space-time mass matrix with scalar and vector coefficients
!
! Returns the element space-time mass matrix of the integrand
! `c1 * test * K * trial`. `c1` is a scalar variable. `K` is a matrix
! made from the vector variable `c2`. `opt` chooses how the routine
! makes `K`.
!
! `term1` and `term2` choose the time derivative of the test and the
! trial function. Use `del_t` for the time derivative and `del_none`
! for the function itself.
!
! The result `ans(:, :, a, b)` is the space matrix for the `a`-th test
! and `b`-th trial time basis function.
!
! The values of `opt` are:
!
! 1. `K` is a column, `c2` times a unit row of size one.
! 2. `K` is a row, a unit column of size one times `c2`.
! 3. `K` is the diagonal matrix with `c2` on its diagonal.
! 4. `K` is the outer product of `c2` with itself.
!
! @note
! `c1rank` and `c2rank` are not read. Their types only select this
! version.
! @endnote
!
! @note
! `term1` and `term2` must be `del_t` or `del_none`, and `opt` must be
! 1, 2, 3 or 4. For any other value, a debug build stops with an error.
! A release build returns a zero-size array.
! @endnote
!
! @note
! `test` and `trial` must use the same time and space quadrature points.
! A debug build stops with an error if the number of points differs.
! @endnote
!
! Examples
!
! - [test 6](|base|STMassMatrix/examples/STMassMatrix_test_6.F90)
! - [test 8](|base|STMassMatrix/examples/STMassMatrix_test_8.F90)
! - [test 9](|base|STMassMatrix/examples/STMassMatrix_test_9.F90)
!
! See also: [[STMassMatrix_Method:mat4_STMassMatrix_3]]

INTERFACE STMassMatrix
  MODULE PURE FUNCTION mat4_STMassMatrix_6(test, trial, term1, term2, &
      & c1, c1rank, c2, c2rank, opt) RESULT(Ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    INTEGER(I4B), INTENT(IN) :: term1
    !! time derivative of the test function, `del_t` or `del_none`
    INTEGER(I4B), INTENT(IN) :: term2
    !! time derivative of the trial function, `del_t` or `del_none`
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! scalar coefficient
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! vector coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank marker of `c1`, scalar
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank marker of `c2`, vector
    INTEGER(I4B), INTENT(IN) :: opt
    !! shape of `K`, 1, 2, 3 or 4
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time mass matrix
  END FUNCTION mat4_STMassMatrix_6
END INTERFACE STMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 6 March 2021
! summary: Space-time mass matrix with scalar and matrix coefficients
!
! Returns the element space-time mass matrix of the integrand
! `c1 * test * c2 * trial`. `c1` is a scalar variable and `c2` is a
! matrix variable.
!
! `term1` and `term2` choose the time derivative of the test and the
! trial function. Use `del_t` for the time derivative and `del_none`
! for the function itself.
!
! The result `ans(:, :, a, b)` is the space matrix for the `a`-th test
! and `b`-th trial time basis function.
!
! @note
! `c1rank` and `c2rank` are not read. Their types only select this
! version.
! @endnote
!
! @note
! `term1` and `term2` must be `del_t` or `del_none`. For any other
! value, a debug build stops with an error. A release build returns a
! zero-size array.
! @endnote
!
! @note
! `test` and `trial` must use the same time and space quadrature points.
! A debug build stops with an error if the number of points differs.
! @endnote
!
! Examples
!
! - [test 7](|base|STMassMatrix/examples/STMassMatrix_test_7.F90)
! - [test 8](|base|STMassMatrix/examples/STMassMatrix_test_8.F90)
! - [test 9](|base|STMassMatrix/examples/STMassMatrix_test_9.F90)
!
! See also: [[STMassMatrix_Method:mat4_STMassMatrix_4]]

INTERFACE STMassMatrix
  MODULE PURE FUNCTION mat4_STMassMatrix_7(test, trial, term1, term2, &
    & c1, c1rank, c2, c2rank) RESULT(Ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    INTEGER(I4B), INTENT(IN) :: term1
    !! time derivative of the test function, `del_t` or `del_none`
    INTEGER(I4B), INTENT(IN) :: term2
    !! time derivative of the trial function, `del_t` or `del_none`
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! scalar coefficient
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! matrix coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank marker of `c1`, scalar
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank marker of `c2`, matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time mass matrix
  END FUNCTION mat4_STMassMatrix_7
END INTERFACE STMassMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE STMassMatrix_Method
