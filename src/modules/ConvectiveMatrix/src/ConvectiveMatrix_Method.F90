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

MODULE ConvectiveMatrix_Method
USE BaseType
USE GlobalData
IMPLICIT NONE
PRIVATE

PUBLIC :: ConvectiveMatrix
PUBLIC :: ConvectiveMatrix_

!----------------------------------------------------------------------------
!                                   ConvectiveMatrix@ConvectiveMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-21
! summary: Returns the convective matrix without a coefficient.
!
! This function builds an element matrix with one derivative.
! It allocates and returns the matrix `ans`.
!
! Exactly one of `term1` and `term2` is `DEL_NONE`.
! The other one selects the derivative.
! In debug builds any other pair stops the program.
! Release builds do not check the pair.
!
! 1. If `term1` is `DEL_NONE`, the derivative acts on the trial function.
! The entry is the integral of `N_I dN_J/dx_k` over the element.
! 2. If `term2` is `DEL_NONE`, the derivative acts on the test function.
! The entry is the integral of `dN_I/dx_k N_J` over the element.
!
! Here `I` runs over the test functions and `J` over the trial functions.
! The direction `k` is `DEL_X`, `DEL_Y` or `DEL_Z`.
!
! If the derivative is `DEL_X_ALL`, the function stacks the matrices of
! all directions in one block matrix.
! Then `opt` selects the layout, and the function makes no copies.
! With `opt = 1`, it stacks the blocks in rows.
! This is the default if `opt` is absent.
! With any other value, it stacks the blocks in columns.
!
! Otherwise `opt` is the number of copies of the matrix.
! The function puts the copies on the diagonal of a block matrix.
!
! Examples
!
! - [test 1](|base|ConvectiveMatrix/examples/ConvectiveMatrix_test_1.F90)
!   with `N` on the test and `dN/dx` on the trial function
! - [test 2](|base|ConvectiveMatrix/examples/ConvectiveMatrix_test_2.F90)
!   with `dN/dx` on the test and `N` on the trial function
! - [test 3](|base|ConvectiveMatrix/examples/ConvectiveMatrix_test_3.F90)
!   with `DEL_X_ALL`
! - [test 6](|base|ConvectiveMatrix/examples/ConvectiveMatrix_test_6.F90)
!   with each direction on the test function
! - [test 7](|base|ConvectiveMatrix/examples/ConvectiveMatrix_test_7.F90)
!   with `DEL_X_ALL` and no `opt`
!
! See also: [[ConvectiveMatrix_]]

INTERFACE ConvectiveMatrix
  MODULE PURE FUNCTION ConvectiveMatrix_1(test, trial, term1, &
      & term2, opt) RESULT(Ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test functions
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial functions
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative on the test function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative on the trial function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies (no copies by default), or the stacking
    !! mode for `DEL_X_ALL` (1 by default)
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! the element matrix
  END FUNCTION ConvectiveMatrix_1
END INTERFACE ConvectiveMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-03-05
! summary: Computes the convective matrix without a coefficient.
!
! This routine does the same as [[ConvectiveMatrix_1]].
! It writes the matrix into the preallocated array `ans` and does not
! allocate memory.
! It returns the used size of the matrix in `nrow` and `ncol`.
!
! @note
! `ans` must be large enough for the matrix.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! @endnote
!
! Examples
!
! - [test 1](|base|ConvectiveMatrix/examples/ConvectiveMatrix__test_1.F90)
! - [test 6](|base|ConvectiveMatrix/examples/ConvectiveMatrix__test_6.F90)
!   with positional arguments
!
! See also: [[ConvectiveMatrix_1]]

INTERFACE ConvectiveMatrix_
  MODULE PURE SUBROUTINE ConvectiveMatrix1_(test, trial, term1, &
      & term2, opt, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test functions
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial functions
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative on the test function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative on the trial function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies (no copies by default), or the stacking
    !! mode for `DEL_X_ALL` (1 by default)
    REAL(DFP), INTENT(inout) :: ans(:, :)
    !! the element matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of the matrix
  END SUBROUTINE ConvectiveMatrix1_
END INTERFACE ConvectiveMatrix_

!----------------------------------------------------------------------------
!                                   ConvectiveMatrix@ConvectiveMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-21
! summary: Returns the convective matrix with a scalar coefficient.
!
! This function builds an element matrix with one derivative and a
! scalar coefficient `c`.
! It allocates and returns the matrix `ans`.
!
! The derivative rules are the same as in [[ConvectiveMatrix_1]].
! The integrand carries the factor `c`.
!
! 1. If `term1` is `DEL_NONE`, the entry is the integral of
! `c N_I dN_J/dx_k`.
! 2. If `term2` is `DEL_NONE`, the entry is the integral of
! `c dN_I/dx_k N_J`.
!
! If the derivative is `DEL_X_ALL`, `opt` selects how the function stacks
! the blocks of all directions.
! If `opt` is absent, it stacks the blocks in rows.
! Otherwise `opt` is the number of diagonal copies.
!
! @note
! `crank` only selects this specific function.
! Pass `TypeFEVariableScalar`.
! @endnote
!
! Examples
!
! - [test 4](|base|ConvectiveMatrix/examples/ConvectiveMatrix_test_4.F90)
!
! See also: [[ConvectiveMatrix_1]]

INTERFACE ConvectiveMatrix
  MODULE PURE FUNCTION ConvectiveMatrix_2(test, trial, c, crank, term1, &
      & term2, opt) RESULT(Ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test functions
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial functions
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank of `c`; pass `TypeFEVariableScalar`
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative on the test function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative on the trial function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies (no copies by default), or the stacking
    !! mode for `DEL_X_ALL` (1 by default)
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! the element matrix
  END FUNCTION ConvectiveMatrix_2
END INTERFACE ConvectiveMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-03-05
! summary: Computes the convective matrix with a scalar coefficient.
!
! This routine does the same as [[ConvectiveMatrix_2]].
! It writes the matrix into the preallocated array `ans` and does not
! allocate memory.
! It returns the used size of the matrix in `nrow` and `ncol`.
!
! @note
! `ans` must be large enough for the matrix.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! @endnote
!
! Examples
!
! - [test 2](|base|ConvectiveMatrix/examples/ConvectiveMatrix__test_2.F90)
! - [test 4](|base|ConvectiveMatrix/examples/ConvectiveMatrix__test_4.F90)
!   with `DEL_X_ALL` and column blocks
! - [test 5](|base|ConvectiveMatrix/examples/ConvectiveMatrix__test_5.F90)
!   with `DEL_X_ALL` on the test function
!
! See also: [[ConvectiveMatrix_2]]

INTERFACE ConvectiveMatrix_
  MODULE PURE SUBROUTINE ConvectiveMatrix2_(test, trial, c, crank, term1, &
      & term2, opt, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test functions
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial functions
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: crank
    !! rank of `c`; pass `TypeFEVariableScalar`
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative on the test function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative on the trial function:
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` or `DEL_NONE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies (no copies by default), or the stacking
    !! mode for `DEL_X_ALL` (1 by default)
    REAL(DFP), INTENT(inout) :: ans(:, :)
    !! the element matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of the matrix
  END SUBROUTINE ConvectiveMatrix2_
END INTERFACE ConvectiveMatrix_

!----------------------------------------------------------------------------
!                                   ConvectiveMatrix@ConvectiveMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-21
! summary: Returns the convective matrix with a vector coefficient.
!
! This function builds the element matrix for a convective velocity `c`.
! It allocates and returns the matrix `ans`.
!
! The derivative is the directional derivative along `c`.
! Here `I` runs over the test functions and `J` over the trial functions.
!
! 1. If `term1` is `DEL_NONE`, the entry is the integral of
! `N_I (c . grad N_J)`.
! 2. If `term2` is `DEL_NONE`, the entry is the integral of
! `(c . grad N_I) N_J`.
!
! The term that is not `DEL_NONE` must be `DEL_X`, `DEL_Y`, `DEL_Z` or
! `DEL_X_ALL`.
! All four give the same matrix.
! In debug builds any other pair of terms stops the program.
!
! If `opt` is present, it is the number of diagonal copies of the matrix.
!
! Examples
!
! - [test 5](|base|ConvectiveMatrix/examples/ConvectiveMatrix_test_5.F90)
!
! See also: [[ConvectiveMatrix_1]]

INTERFACE ConvectiveMatrix
  MODULE PURE FUNCTION ConvectiveMatrix_3(test, trial, c, crank, term1, &
      & term2, opt) RESULT(Ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test functions
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial functions
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector coefficient, the convective velocity
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`; pass `TypeFEVariableVector`
    INTEGER(I4B), INTENT(IN) :: term1
    !! `DEL_NONE` puts the derivative on the trial function.
    !! Any other value puts it on the test function.
    INTEGER(I4B), INTENT(IN) :: term2
    !! `DEL_NONE` if and only if `term1` is not `DEL_NONE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! the element matrix
  END FUNCTION ConvectiveMatrix_3
END INTERFACE ConvectiveMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-03-05
! summary: Computes the convective matrix with a vector coefficient.
!
! This routine does the same as [[ConvectiveMatrix_3]].
! It writes the matrix into the preallocated array `ans` and does not
! allocate memory.
! It returns the used size of the matrix in `nrow` and `ncol`.
!
! @note
! `ans` must be large enough for the matrix.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! @endnote
!
! Examples
!
! - [test 3](|base|ConvectiveMatrix/examples/ConvectiveMatrix__test_3.F90)
!
! See also: [[ConvectiveMatrix_3]]

INTERFACE ConvectiveMatrix_
  MODULE PURE SUBROUTINE ConvectiveMatrix3_(test, trial, c, crank, term1, &
      & term2, opt, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test functions
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial functions
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector coefficient, the convective velocity
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! rank of `c`; pass `TypeFEVariableVector`
    INTEGER(I4B), INTENT(IN) :: term1
    !! `DEL_NONE` puts the derivative on the trial function.
    !! Any other value puts it on the test function.
    INTEGER(I4B), INTENT(IN) :: term2
    !! `DEL_NONE` if and only if `term1` is not `DEL_NONE`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies
    REAL(DFP), INTENT(inout) :: ans(:, :)
    !! the element matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of the matrix
  END SUBROUTINE ConvectiveMatrix3_
END INTERFACE ConvectiveMatrix_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ConvectiveMatrix_Method
