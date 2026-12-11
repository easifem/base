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

END MODULE STConvectiveMatrix_Method
