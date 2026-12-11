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

MODULE STConvectiveMatrix_Method
USE BaseType
USE GlobalData
IMPLICIT NONE
PRIVATE

PUBLIC :: STConvectiveMatrix

!----------------------------------------------------------------------------
!                                       STConvectiveMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-22
! summary: Returns the space-time convective matrix without a coefficient
!
! Returns a rank-4 array.
! It holds a derivative of the test function times a derivative of the
! trial function.
! The coefficient is 1.
!
! In `ans(I, J, a, b)`, `I` is a space node and `a` a time function of
! the test function.
! Likewise `J` and `b` belong to the trial function.
!
! `term1` selects the derivative of the test function.
! `term2` selects the derivative of the trial function.
! The function handles these pairs:
!
! - `term1 = DEL_NONE` with `term2` a space derivative.
! - `term1` a space derivative with `term2 = DEL_NONE`.
! - `term1` a space derivative with `term2 = DEL_T`.
! - `term1 = DEL_T` with `term2` a space derivative.
!
! A space derivative may also be `DEL_X_ALL`.
! It joins the blocks of all space directions into one matrix.
!
! The meaning of `opt` depends on the space derivative:
!
! - `DEL_X`, `DEL_Y` or `DEL_Z`: the number of diagonal copies.
! - `DEL_X_ALL`: the layout of the blocks.
!
! @note
! With `DEL_X_ALL` the function makes no diagonal copies.
! For example, `opt = 3` selects the column layout.
! @endnote
!
! @note
! For any other pair the function stops the program in debug mode.
! In release mode `ans` stays unallocated.
! @endnote
!
! Changes:
!   - 2026-12-11: `opt` defaults to 1 with `DEL_X_ALL`
!   - 2026-12-11: Stops for unsupported pairs in debug mode
!
! Examples
!
! - [test 1](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_1.F90)
!   with `DEL_X` and `opt`
! - [test 2](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_2.F90)
!   with `DEL_X_ALL`
! - [test 8](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_8.F90)
!   with `DEL_X_ALL` and the default `opt`
!
! See also: [[Mat4_STConvectiveMatrix_2]]

INTERFACE
  MODULE PURE FUNCTION Mat4_STConvectiveMatrix_1(test, trial, &
    & term1, term2, opt, projecton) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    !! one entry per time quadrature point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    !! one entry per time quadrature point
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative of the test function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative of the trial function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! For a single space derivative, `opt = n` makes `n` diagonal
    !! copies of the space matrix. Default is no copies.
    !! For `DEL_X_ALL`, `opt = 1` stacks the blocks by rows.
    !! Any other value places the blocks side by side. Default is 1.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: projecton
    !! Not used by this function.
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! returned finite element matrix.
  END FUNCTION Mat4_STConvectiveMatrix_1
END INTERFACE

INTERFACE STConvectiveMatrix
  MODULE PROCEDURE Mat4_STConvectiveMatrix_1
END INTERFACE STConvectiveMatrix

!----------------------------------------------------------------------------
!                                       STConvectiveMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-22
! summary: Returns the space-time convective matrix, scalar coefficient
!
! Returns a rank-4 array.
! It holds a derivative of the test function times a derivative of the
! trial function.
! The scalar coefficient `c` multiplies the integrand.
!
! In `ans(I, J, a, b)`, `I` is a space node and `a` a time function of
! the test function.
! Likewise `J` and `b` belong to the trial function.
!
! `term1` selects the derivative of the test function.
! `term2` selects the derivative of the trial function.
! The supported pairs and the meaning of `opt` are the same as in
! [[Mat4_STConvectiveMatrix_1]].
!
! @note
! For any unsupported pair the function stops the program in debug mode.
! In release mode `ans` stays unallocated.
! @endnote
!
! Changes:
!   - 2026-12-11: `opt` defaults to 1 with `DEL_X_ALL`
!   - 2026-12-11: Stops for unsupported pairs in debug mode
!
! Examples
!
! - [test 3](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_3.F90)
! - [test 8](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_8.F90)
!   with `DEL_X_ALL` and the default `opt`
!
! See also: [[Mat4_STConvectiveMatrix_1]]

INTERFACE
  MODULE PURE FUNCTION Mat4_STConvectiveMatrix_2(test, trial, c, crank, &
    & term1, term2, opt, projecton) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    !! one entry per time quadrature point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    !! one entry per time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! scalar coefficient
    TYPE(FEVariableScalar_), INTENT( IN ) :: crank
    !! marks `c` as scalar, selects this overload
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative of the test function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative of the trial function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! For a single space derivative, `opt = n` makes `n` diagonal
    !! copies of the space matrix. Default is no copies.
    !! For `DEL_X_ALL`, `opt = 1` stacks the blocks by rows.
    !! Any other value places the blocks side by side. Default is 1.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: projecton
    !! Not used by this function.
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! returned finite element matrix.
  END FUNCTION Mat4_STConvectiveMatrix_2
END INTERFACE

INTERFACE STConvectiveMatrix
  MODULE PROCEDURE Mat4_STConvectiveMatrix_2
END INTERFACE STConvectiveMatrix

!----------------------------------------------------------------------------
!                                       STConvectiveMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-22
! summary: Returns the space-time convective matrix, velocity coefficient
!
! Returns the space-time matrix of a convective term with a velocity
! `c`, as a rank-4 array.
! The velocity multiplies a space gradient, written `c . grad`.
! The gradient acts on the trial function if `term1` is `DEL_NONE`.
! It acts on the test function if `term1` is a space derivative and
! `term2` is `DEL_NONE`.
!
! In `ans(I, J, a, b)`, `I` is a space node and `a` a time function of
! the test function.
! Likewise `J` and `b` belong to the trial function.
!
! `term1` selects the derivative of the test function.
! `term2` selects the derivative of the trial function.
! If both are space derivatives, `projecton` chooses where the
! projection of `c` acts.
! With `projecton = "trial"` it acts on the trial function.
! This is the default.
! Any other value makes it act on the test function.
!
! The term on the projected side only selects the side.
! Its direction has no effect, because `c . grad` replaces it.
! For example, `DEL_X` and `DEL_Y` give the same matrix there.
!
! If `term1` is a space derivative, `term2` can be any term.
! If `term1` is `DEL_NONE` or `DEL_T`, `term2` must be a space
! derivative.
!
! @note
! For any other pair the function stops the program in debug mode.
! In release mode `ans` stays unallocated.
! @endnote
!
! Changes:
!   - 2026-12-11: `projecton` defaults to `"trial"`
!   - 2026-12-11: `opt` defaults to 1 for block layouts
!   - 2026-12-11: Supports `DEL_X_ALL` for both terms
!   - 2026-12-11: Stops for unsupported pairs in debug mode
!
! Examples
!
! - [test 4](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_4.F90)
! - [test 7](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_7.F90)
!   with the default `projecton`
! - [test 8](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_8.F90)
!   with `DEL_X_ALL` and the default `opt`
! - [test 9](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_9.F90)
!   with `DEL_X_ALL` for both terms
!
! See also: [[Mat4_STConvectiveMatrix_1]]

INTERFACE
  MODULE PURE FUNCTION Mat4_STConvectiveMatrix_3(test, trial, c, crank, &
    & term1, term2, opt, projecton) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    !! one entry per time quadrature point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    !! one entry per time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector FEVariable, the convective velocity
    TYPE(FEVariableVector_), INTENT( IN ) :: crank
    !! marks `c` as vector, selects this overload
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative of the test function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative of the trial function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! If one term is `DEL_X_ALL` and the other a space derivative,
    !! `opt = 1` stacks the blocks by rows.
    !! Any other value places the blocks side by side. Default is 1.
    !! For all other pairs, `opt = n` makes `n` diagonal copies of the
    !! space matrix. Default is no copies.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: projecton
    !! `"trial"` takes the projection of `c` on the trial function.
    !! Any other value takes the projection on the test function.
    !! Default is `"trial"`.
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! returned finite element matrix.
  END FUNCTION Mat4_STConvectiveMatrix_3
END INTERFACE

INTERFACE STConvectiveMatrix
  MODULE PROCEDURE Mat4_STConvectiveMatrix_3
END INTERFACE STConvectiveMatrix

!----------------------------------------------------------------------------
!                                       STConvectiveMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-22
! summary: Returns the space-time convective matrix, scalar and velocity
!
! Returns a rank-4 array for a convective term.
! The term has a scalar coefficient `c1` and a velocity `c2`.
! The scalar `c1` is typically the density.
!
! This function works like [[Mat4_STConvectiveMatrix_3]].
! The scalar `c1` multiplies the integrand.
! The velocity `c2` plays the role of `c` there.
!
! In `ans(I, J, a, b)`, `I` is a space node and `a` a time function of
! the test function.
! Likewise `J` and `b` belong to the trial function.
!
! The supported pairs are also the same.
! The direction of the term on the projected side has no effect.
!
! @note
! For any other pair the function stops the program in debug mode.
! In release mode `ans` stays unallocated.
! @endnote
!
! Changes:
!   - 2026-12-11: `projecton` defaults to `"trial"`
!   - 2026-12-11: `opt` defaults to 1 for block layouts
!   - 2026-12-11: Stops for unsupported pairs in debug mode
!
! Examples
!
! - [test 5](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_5.F90)
! - [test 7](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_7.F90)
!   with the default `projecton`
! - [test 8](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_8.F90)
!   with `DEL_X_ALL` and the default `opt`
!
! See also: [[Mat4_STConvectiveMatrix_3]]

INTERFACE
  MODULE PURE FUNCTION Mat4_STConvectiveMatrix_4(test, trial, c1, c2, &
      & c1rank, c2rank, term1, term2, opt, projecton) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    !! one entry per time quadrature point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    !! one entry per time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar FEVariable, for example the density
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector FEVariable, the convective velocity
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! marks `c1` as scalar, selects this overload
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! marks `c2` as vector, selects this overload
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative of the test function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative of the trial function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! If one term is `DEL_X_ALL` and the other a space derivative,
    !! `opt = 1` stacks the blocks by rows.
    !! Any other value places the blocks side by side. Default is 1.
    !! For all other pairs, `opt = n` makes `n` diagonal copies of the
    !! space matrix. Default is no copies.
    CHARACTER(LEN=*), OPTIONAL, INTENT(IN) :: projecton
    !! `"trial"` takes the projection of `c2` on the trial function.
    !! Any other value takes the projection on the test function.
    !! Default is `"trial"`.
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! returned finite element matrix.
  END FUNCTION Mat4_STConvectiveMatrix_4
END INTERFACE

INTERFACE STConvectiveMatrix
  MODULE PROCEDURE Mat4_STConvectiveMatrix_4
END INTERFACE STConvectiveMatrix

!----------------------------------------------------------------------------
!                                       STConvectiveMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-22
! summary: Returns the space-time convective matrix in block form, with a
!   velocity
!
! Returns the space-time matrix of a convective term with a velocity `c`.
! The matrix is built from `nsd x nsd` blocks of the product
! `v(i) dN/dx(j)`, where `nsd` is the number of space dimensions.
! The index `i` runs over the velocity components.
! The index `j` runs over the space directions.
!
! `opt(1)` selects which index belongs to the rows:
!
! - `opt(1) = 1`: the velocity index `i` is on the row blocks.
! - `opt(1) = 2`: the velocity index `i` is on the column blocks.
!
! `opt` is an array of size 1, for example `opt = [1]`.
! The array selects this overload; a scalar `opt` selects
! [[Mat4_STConvectiveMatrix_3]].
! Any other value of `opt(1)` stops the program in debug mode.
!
! Exactly one of `term1` and `term2` must be a space derivative.
! The other one must be `DEL_NONE` or `DEL_T`.
! The space derivative may be `DEL_X`, `DEL_Y`, `DEL_Z` or `DEL_X_ALL`.
! All four give the same result, because the blocks already cover every
! space direction.
!
! In one space dimension there is a single block.
! Then both values of `opt(1)` give the same result.
!
! @note
! For any other pair the function stops the program in debug mode.
! In release mode `ans` stays unallocated.
! @endnote
!
! Changes:
!   - 2026-12-11: Stops for unsupported pairs in debug mode
!   - 2026-12-11: Stops if `opt(1)` is not 1 or 2 in debug mode
!
! Examples
!
! - [test 6](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_6.F90)
!
! See also: [[Mat4_STConvectiveMatrix_6]]

INTERFACE
  MODULE PURE FUNCTION Mat4_STConvectiveMatrix_5(test, trial, c, crank, &
    & term1, term2, opt) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    !! one entry per time quadrature point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    !! one entry per time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector FEVariable, the convective velocity
    TYPE(FEVariableVector_), INTENT(IN) :: crank
    !! marks `c` as vector, selects this overload
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative of the test function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative of the trial function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER( I4B ), INTENT( IN ) :: opt(1)
    !! `opt(1) = 1` gives `v(i) dNTdXt(:,:,j)`
    !! `opt(1) = 2` gives `dNTdXt(:,:,i) v(j)`
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! returned finite element matrix.
  END FUNCTION Mat4_STConvectiveMatrix_5
END INTERFACE

INTERFACE STConvectiveMatrix
  MODULE PROCEDURE Mat4_STConvectiveMatrix_5
END INTERFACE STConvectiveMatrix

!----------------------------------------------------------------------------
!                                       STConvectiveMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-22
! summary: Returns the space-time convective matrix in block form, with
!   a scalar and a velocity
!
! Returns the space-time matrix of a convective term with a scalar
! coefficient `c1` and a velocity `c2`.
! The scalar `c1` is typically the density.
! The matrix is built from `nsd x nsd` blocks, as in
! [[Mat4_STConvectiveMatrix_5]].
! The scalar `c1` multiplies the integrand.
!
! `opt(1)` selects which index belongs to the rows:
!
! - `opt(1) = 1`: the velocity index `i` is on the row blocks.
! - `opt(1) = 2`: the velocity index `i` is on the column blocks.
!
! `opt` is an array of size 1, for example `opt = [1]`.
! The array selects this overload; a scalar `opt` selects
! [[Mat4_STConvectiveMatrix_4]].
! Any other value of `opt(1)` stops the program in debug mode.
!
! The function handles these pairs:
!
! - `term1 = DEL_NONE` with `term2` a space derivative.
! - `term1 = DEL_T` with `term2` a space derivative.
! - `term1` a space derivative with `term2 = DEL_NONE`.
! - `term1` a space derivative with `term2 = DEL_T`.
! - `term1` and `term2` both space derivatives.
!
! In the last case, `projecton = "trial"` takes the projection of `c2`
! on the trial function.
! This is the default.
! Any other value takes the projection on the test function.
!
! A space derivative is `DEL_X`, `DEL_Y`, `DEL_Z` or `DEL_X_ALL`.
! All four give the same result, because the blocks already cover every
! space direction.
!
! @note
! For any other pair the function stops the program in debug mode.
! In release mode `ans` stays unallocated.
! @endnote
!
! Changes:
!   - 2026-12-11: `projecton` defaults to `"trial"`. Values other than
!     `"trial"` select the test function
!   - 2026-12-11: Supports `DEL_X_ALL`
!   - 2026-12-11: Stops for unsupported pairs in debug mode
!   - 2026-12-11: Stops if `opt(1)` is not 1 or 2 in debug mode
!
! Examples
!
! - [test 6](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_6.F90)
! - [test 7](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_7.F90)
!   with the default `projecton`
! - [test 9](|base|STConvectiveMatrix/examples/STConvectiveMatrix_test_9.F90)
!   with `DEL_X_ALL`
!
! See also: [[Mat4_STConvectiveMatrix_5]]

INTERFACE
  MODULE PURE FUNCTION Mat4_STConvectiveMatrix_6(test, trial, c1, &
    & c2, c1rank, c2rank, term1, term2, opt, projecton) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! space-time shape data of the test function
    !! one entry per time quadrature point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! space-time shape data of the trial function
    !! one entry per time quadrature point
    TYPE(FEVariable_), INTENT(IN) :: c1
    !! scalar FEVariable, for example the density
    TYPE(FEVariable_), INTENT(IN) :: c2
    !! vector FEVariable, the convective velocity
    TYPE(FEVariableScalar_), INTENT( IN ) :: c1rank
    !! marks `c1` as scalar, selects this overload
    TYPE(FEVariableVector_), INTENT( IN ) :: c2rank
    !! marks `c2` as vector, selects this overload
    INTEGER(I4B), INTENT(IN) :: term1
    !! derivative of the test function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER(I4B), INTENT(IN) :: term2
    !! derivative of the trial function
    !! `DEL_NONE` => no derivative
    !! `DEL_X`, `DEL_Y`, `DEL_Z`, `DEL_X_ALL` => space derivative
    !! `DEL_T` => time derivative
    INTEGER( I4B ), INTENT( IN ) :: opt(1)
    !! `opt(1) = 1` gives `v(i) dNTdXt(:,:,j)`
    !! `opt(1) = 2` gives `dNTdXt(:,:,i) v(j)`
    CHARACTER(LEN=*), OPTIONAL, INTENT( IN ) :: projecton
    !! `"trial"` takes the projection of `c2` on the trial function.
    !! Any other value takes the projection on the test function.
    !! Default is `"trial"`.
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! returned finite element matrix.
  END FUNCTION Mat4_STConvectiveMatrix_6
END INTERFACE

INTERFACE STConvectiveMatrix
  MODULE PROCEDURE Mat4_STConvectiveMatrix_6
END INTERFACE STConvectiveMatrix

!----------------------------------------------------------------------------
!                        Private helpers of the STConvectiveMatrix submodules
!----------------------------------------------------------------------------

! The helpers below are PRIVATE (default accessibility of the
! module). They are implemented in the submodules
! STConvectiveMatrix_Method@STCM_N.F90 and @Methods.F90.

!----------------------------------------------------------------------------
!                                                      MakeDiagonalCopiesIJab
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE MakeDiagonalCopiesIJab(ans, ncopy)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    INTEGER(I4B), INTENT(IN) :: ncopy
  END SUBROUTINE MakeDiagonalCopiesIJab
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_1
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_1a(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! Convective velocity, it can be
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_none
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_dx
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
  END SUBROUTINE STCM_1a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_1b(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! Convective velocity, it can be
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_dx
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_none
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
  END SUBROUTINE STCM_1b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_2
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_2a(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_none
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x, del_y, del_z
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! ncopy
    !! Define internal variables
  END SUBROUTINE STCM_2a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_2b(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x, del_y, del_z
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_none
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
  END SUBROUTINE STCM_2b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_3
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_3a(ans, test, trial, term1, &
    & term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! none
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x_all
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar varible
    INTEGER( I4B ), INTENT( IN ) :: opt
    !! 1 Mi1
    !! 2 M1i
  END SUBROUTINE STCM_3a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_3b(ans, test, trial, term1, &
    & term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x_all
    INTEGER(I4B), INTENT(IN) :: term2
    !! none
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar varible
    INTEGER( I4B ), INTENT( IN ) :: opt
    !! 1 --> Mi1
    !! 2 --> M1i
  END SUBROUTINE STCM_3b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_4
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_4a(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_t
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x, del_y, del_z
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! Define internal variables
  END SUBROUTINE STCM_4a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_4b(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x, del_y, del_z
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_t
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! Define internal variables
  END SUBROUTINE STCM_4b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_5
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_5a(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_t
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x_all
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar varible
    INTEGER( I4B ), INTENT( IN ) :: opt
    !! 1
    !! 2
  END SUBROUTINE STCM_5a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_5b(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x_all
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_t
    TYPE(FEVariable_), OPTIONAL, INTENT(IN) :: c
    !! Scalar variable
    INTEGER( I4B ), INTENT( IN ) :: opt
    !! 1
    !! 2
    !! Define internal variables
  END SUBROUTINE STCM_5b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_6
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_6a(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! dx, dy, dz
    INTEGER(I4B), INTENT(IN) :: term2
    !! dx, dy, dz
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! projecton --> trial
  END SUBROUTINE STCM_6a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_6b(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! dx, dy, dz
    INTEGER(I4B), INTENT(IN) :: term2
    !! dx, dy, dz
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! projecton --> test
  END SUBROUTINE STCM_6b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_7
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_7a(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x_all
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x_all, del_x, del_y, del_z
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector varible
    INTEGER( I4B ), INTENT( IN ) :: opt
    !! 1
    !! 2
  END SUBROUTINE STCM_7a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_7b(ans, test, trial, term1, term2, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x, del_y, del_z
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x_all
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector varible
    INTEGER( I4B ), INTENT( IN ) :: opt
  END SUBROUTINE STCM_7b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_8
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_8a(ans, test, trial, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector fe variable
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! ncopy
    !! term1 = del_t
    !! term2 = del_x, del_y, del_z
    !! projecton = trial
  END SUBROUTINE STCM_8a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_8b(ans, test, trial, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector fe variable
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! ncopy
    !! term1 = del_x, del_y, del_z
    !! term2 = del_t
    !! projecton = test
  END SUBROUTINE STCM_8b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                      STCM_9
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_9a(ans, test, trial, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar variable
    TYPE(FEVariable_), INTENT(IN) :: c
    !! convective velocity
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! ncopy
    !! term1 = del_none
    !! term2 = del_x, del_y, del_z, del_x_all
  END SUBROUTINE STCM_9a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_9b(ans, test, trial, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar variable
    TYPE(FEVariable_), INTENT(IN) :: c
    !! convective velocity
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! ncopy
    !! term1 = del_x, del_y, del_z, del_x_all
    !! term2 = del_none
  END SUBROUTINE STCM_9b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_10
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_10a(ans, test, trial, term1, term2, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! dx, dy, dz
    INTEGER(I4B), INTENT(IN) :: term2
    !! dx, dy, dz
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! Scalar variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! projecton-->trial
  END SUBROUTINE STCM_10a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_10b(ans, test, trial, term1, term2, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! dx, dy, dz
    INTEGER(I4B), INTENT(IN) :: term2
    !! dx, dy, dz
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! Scalar variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! projecton --> "test"
  END SUBROUTINE STCM_10b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_11
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_11a(ans, test, trial, term1, term2, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x_all
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x_all, or (del_x, del_y, del_z)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar varible
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector varible
    INTEGER( I4B ), INTENT( IN ) :: opt
    !! 1, 2
  END SUBROUTINE STCM_11a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_11b(ans, test, trial, term1, term2, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    INTEGER(I4B), INTENT(IN) :: term1
    !! del_x_all, or (del_x, del_y, del_z)
    INTEGER(I4B), INTENT(IN) :: term2
    !! del_x_all
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar varible
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector varible
    INTEGER( I4B ), INTENT( IN ) :: opt
    !! 1, 2
  END SUBROUTINE STCM_11b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_12
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_12a(ans, test, trial, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar fe variable
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector fe variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! ncopy
    !! term1 = del_t
    !! term2 = del_x, del_y, del_z, del_x_all
    !! projecton --> trial
  END SUBROUTINE STCM_12a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_12b(ans, test, trial, rho, c, opt)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar fe variable
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector fe variable
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! ncopy
    !! term1 = del_x, del_y, del_z, del_x_all
    !! term2 = del_t
    !! projecton --> test
  END SUBROUTINE STCM_12b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_13
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_13a(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_none
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 1
  END SUBROUTINE STCM_13a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_13b(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_none
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 2
  END SUBROUTINE STCM_13b
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_13c(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_none
    !! opt = 1
  END SUBROUTINE STCM_13c
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_13d(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_none
    !! opt = 2
  END SUBROUTINE STCM_13d
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_14
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_14a(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_t
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 1
  END SUBROUTINE STCM_14a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_14b(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_t
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 2
  END SUBROUTINE STCM_14b
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_14c(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_t
    !! opt = 1
  END SUBROUTINE STCM_14c
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_14d(ans, test, trial, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_t
    !! opt = 2
  END SUBROUTINE STCM_14d
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_15
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_15a(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_none
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 1
  END SUBROUTINE STCM_15a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_15b(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_none
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 2
  END SUBROUTINE STCM_15b
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_15c(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_none
    !! opt = 1
  END SUBROUTINE STCM_15c
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_15d(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_none
    !! opt = 2
  END SUBROUTINE STCM_15d
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_16
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_16a(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_t
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 1
  END SUBROUTINE STCM_16a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_16b(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_t
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 2
  END SUBROUTINE STCM_16b
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_16c(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_t
    !! opt = 1
  END SUBROUTINE STCM_16c
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_16d(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_t
    !! opt = 2
  END SUBROUTINE STCM_16d
END INTERFACE

!----------------------------------------------------------------------------
!                                                                     STCM_17
!----------------------------------------------------------------------------

INTERFACE
  MODULE PURE SUBROUTINE STCM_17a(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 1
    !! projecton test
  END SUBROUTINE STCM_17a
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_17b(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 2
    !! projecton test
  END SUBROUTINE STCM_17b
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_17c(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 1
    !! projecton trial
  END SUBROUTINE STCM_17c
END INTERFACE

INTERFACE
  MODULE PURE SUBROUTINE STCM_17d(ans, test, trial, rho, c)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: ans(:, :, :, :)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    TYPE(FEVariable_), INTENT(IN) :: rho
    !! scalar
    TYPE(FEVariable_), INTENT(IN) :: c
    !! vector variable
    !! term1 = del_x_all, del_x, del_y, del_z
    !! term2 = del_x_all, del_x, del_y, del_z
    !! opt = 2
    !! projecton trial
  END SUBROUTINE STCM_17d
END INTERFACE

END MODULE STConvectiveMatrix_Method
