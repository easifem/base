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

MODULE STDiffusionMatrix_Method
USE BaseType
USE GlobalData
IMPLICIT NONE
PRIVATE

PUBLIC :: STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                         STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix without a coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient is one.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int \nabla (N^I T^a) \cdot \nabla (N^J T^b)
!   \, d\Omega \, dt $$
!
! Examples
!
! - [test 1](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_1.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_1(test, trial, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_1
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_1
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a scalar coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `k` is a scalar field.
! The routine interpolates `k` at the quadrature points of `trial`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int k \, \nabla (N^I T^a) \cdot \nabla (N^J T^b)
!   \, d\Omega \, dt $$
!
! Examples
!
! - [test 2](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_2.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_2(test, trial, k, krank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: k
    !! scalar diffusion coefficient
    TYPE(FEVariableScalar_), INTENT( IN ) :: krank
    !! tag that selects a scalar coefficient, use `TypeFEVariableScalar`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_2
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_2
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a vector coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `k` is a vector field.
! The routine projects the test and trial gradients on `k`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int (\mathbf{k} \cdot \nabla (N^I T^a))
!   (\mathbf{k} \cdot \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 3](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_3.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_3(test, trial, k, krank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: k
    !! vector coefficient
    TYPE(FEVariableVector_), INTENT( IN ) :: krank
    !! tag that selects a vector coefficient, use `TypeFEVariableVector`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_3
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_3
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a matrix coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `k` is a matrix field, for example a conductivity
! tensor.
! The routine interpolates `k` at the quadrature points of `trial`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int \nabla (N^I T^a) \cdot
!   (\mathbf{k} \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 3](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_3.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_4(test, trial, k, krank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: k
    !! matrix coefficient
    TYPE(FEVariableMatrix_), INTENT( IN ) :: krank
    !! tag that selects a matrix coefficient, use `TypeFEVariableMatrix`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_4
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_4
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with two scalar coefficients
!
! Returns the space-time diffusion matrix of an element.
! Both coefficients `c1` and `c2` are scalar fields.
! The routine interpolates them at the quadrature points of `trial`.
! It multiplies them to get one scalar coefficient.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int c_1 c_2 \, \nabla (N^I T^a) \cdot
!   \nabla (N^J T^b) \, d\Omega \, dt $$
!
! Examples
!
! - [test 4](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_4.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_5(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a scalar
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a scalar
    TYPE(FEVariableScalar_), INTENT( IN ) :: c1rank
    !! tag that selects a scalar `c1`, use `TypeFEVariableScalar`
    TYPE(FEVariableScalar_), INTENT( IN ) :: c2rank
    !! tag that selects a scalar `c2`, use `TypeFEVariableScalar`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_5
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_5
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a scalar and a vector
!   coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `c1` is a scalar field.
! The coefficient `c2` is a vector field.
! The routine projects the test and trial gradients on `c2`.
! The routine interpolates `c1` at the quadrature points of `trial`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int c_1 (\mathbf{c}_2 \cdot \nabla (N^I T^a))
!   (\mathbf{c}_2 \cdot \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 5](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_5.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_6(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a scalar
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a vector
    TYPE(FEVariableScalar_), INTENT( IN ) :: c1rank
    !! tag that selects a scalar `c1`, use `TypeFEVariableScalar`
    TYPE(FEVariableVector_), INTENT( IN ) :: c2rank
    !! tag that selects a vector `c2`, use `TypeFEVariableVector`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_6
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_6
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a scalar and a matrix
!   coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `c1` is a scalar field.
! The coefficient `c2` is a matrix field.
! The routine interpolates both at the quadrature points of `trial`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int c_1 \, \nabla (N^I T^a) \cdot
!   (\mathbf{c}_2 \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 4](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_4.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_7(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a scalar
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a matrix
    TYPE(FEVariableScalar_), INTENT( IN ) :: c1rank
    !! tag that selects a scalar `c1`, use `TypeFEVariableScalar`
    TYPE(FEVariableMatrix_), INTENT( IN ) :: c2rank
    !! tag that selects a matrix `c2`, use `TypeFEVariableMatrix`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_7
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_7
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a vector and a scalar
!   coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `c1` is a vector field.
! The coefficient `c2` is a scalar field.
! The result is the same as the one for a scalar `c1` and a vector `c2`.
! The two coefficients only swap their roles.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int c_2 (\mathbf{c}_1 \cdot \nabla (N^I T^a))
!   (\mathbf{c}_1 \cdot \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 5](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_5.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_8(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a vector
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a scalar
    TYPE(FEVariableVector_), INTENT( IN ) :: c1rank
    !! tag that selects a vector `c1`, use `TypeFEVariableVector`
    TYPE(FEVariableScalar_), INTENT( IN ) :: c2rank
    !! tag that selects a scalar `c2`, use `TypeFEVariableScalar`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_8
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_8
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with two vector coefficients
!
! Returns the space-time diffusion matrix of an element.
! Both coefficients `c1` and `c2` are vector fields.
! The test function gradient is projected on `c1`.
! The trial function gradient is projected on `c2`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int (\mathbf{c}_1 \cdot \nabla (N^I T^a))
!   (\mathbf{c}_2 \cdot \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 5](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_5.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_9(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a vector
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a vector
    TYPE(FEVariableVector_), INTENT( IN ) :: c1rank
    !! tag that selects a vector `c1`, use `TypeFEVariableVector`
    TYPE(FEVariableVector_), INTENT( IN ) :: c2rank
    !! tag that selects a vector `c2`, use `TypeFEVariableVector`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_9
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_9
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a vector and a matrix
!   coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `c1` is a vector field.
! The coefficient `c2` is a matrix field.
! The routine interpolates both at the quadrature points of `trial`.
! It multiplies the transpose of `c1` by `c2` to get one vector.
! It projects the test and trial gradients on this vector.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Changes:
!   - 2026-12-11: Implemented, the result was unallocated before
!
! Formula:
!   $$ \mathbf{c} = \mathbf{c}_2^T \mathbf{c}_1 $$
!
!   $$ A_{IJab} = \int (\mathbf{c} \cdot \nabla (N^I T^a))
!   (\mathbf{c} \cdot \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 8](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_8.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_10(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a vector
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a matrix
    TYPE(FEVariableVector_), INTENT( IN ) :: c1rank
    !! tag that selects a vector `c1`, use `TypeFEVariableVector`
    TYPE(FEVariableMatrix_), INTENT( IN ) :: c2rank
    !! tag that selects a matrix `c2`, use `TypeFEVariableMatrix`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_10
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_10
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a matrix and a scalar
!   coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `c1` is a matrix field.
! The coefficient `c2` is a scalar field.
! The routine gives the same result as the version with a scalar `c1`
! and a matrix `c2`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int c_2 \, \nabla (N^I T^a) \cdot
!   (\mathbf{c}_1 \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 4](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_4.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_11(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a matrix
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a scalar
    TYPE(FEVariableMatrix_), INTENT( IN ) :: c1rank
    !! tag that selects a matrix `c1`, use `TypeFEVariableMatrix`
    TYPE(FEVariableScalar_), INTENT( IN ) :: c2rank
    !! tag that selects a scalar `c2`, use `TypeFEVariableScalar`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_11
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_11
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a matrix and a vector
!   coefficient
!
! Returns the space-time diffusion matrix of an element.
! The coefficient `c1` is a matrix field.
! The coefficient `c2` is a vector field.
! The routine interpolates both at the quadrature points of `trial`.
! It multiplies `c1` by `c2` to get one vector.
! It projects the test and trial gradients on this vector.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Changes:
!   - 2026-12-11: Implemented, the result was unallocated before
!
! Formula:
!   $$ \mathbf{c} = \mathbf{c}_1 \mathbf{c}_2 $$
!
!   $$ A_{IJab} = \int (\mathbf{c} \cdot \nabla (N^I T^a))
!   (\mathbf{c} \cdot \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 8](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_8.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_12(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a matrix
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a vector
    TYPE(FEVariableMatrix_), INTENT( IN ) :: c1rank
    !! tag that selects a matrix `c1`, use `TypeFEVariableMatrix`
    TYPE(FEVariableVector_), INTENT( IN ) :: c2rank
    !! tag that selects a vector `c2`, use `TypeFEVariableVector`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_12
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_12
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with two matrix coefficients
!
! Returns the space-time diffusion matrix of an element.
! Both coefficients `c1` and `c2` are matrix fields.
! The routine interpolates them at the quadrature points of `trial`.
! It multiplies them as matrices, `c1` times `c2`.
!
! The result is a four-dimensional array `ans(I, J, a, b)`.
! `I` and `J` are space shape function indices of the test and trial
! functions.
! `a` and `b` are time shape function indices of the test and trial
! functions.
!
! If `opt` is present, `ans` holds `opt` diagonal copies of the matrix.
! The first two extents of `ans` are then multiplied by `opt`.
!
! Formula:
!   $$ A_{IJab} = \int \nabla (N^I T^a) \cdot
!   (\mathbf{c}_1 \mathbf{c}_2 \nabla (N^J T^b)) \, d\Omega \, dt $$
!
! Examples
!
! - [test 4](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_4.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_13(test, trial, c1, c2, &
    & c1rank, c2rank, opt) &
    & RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a matrix
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a matrix
    TYPE(FEVariableMatrix_), INTENT( IN ) :: c1rank
    !! tag that selects a matrix `c1`, use `TypeFEVariableMatrix`
    TYPE(FEVariableMatrix_), INTENT( IN ) :: c2rank
    !! tag that selects a matrix `c2`, use `TypeFEVariableMatrix`
    INTEGER( I4B ), OPTIONAL, INTENT( IN ) :: opt
    !! number of diagonal copies of the matrix
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_13
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_13
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a scalar coefficient, in
!   block layout
!
! Returns the space-time diffusion matrix of an element in block form.
! The coefficient `k` is a scalar field.
! The routine interpolates it at the quadrature points of `trial`.
!
! The result is `ans(I, J, a, b)`.
! The first two extents are `nsd` times the number of space shape
! functions, where `nsd` is the number of space dimensions.
! The last two extents are the numbers of time shape functions.
! The matrix has `nsd` by `nsd` blocks, one for each pair of
! derivative directions `p` and `q`.
!
! The value `opt(1)` selects the layout.
! If `opt(1)` is 1, block `(p, q)` uses the derivative `p` of the test
! function and the derivative `q` of the trial function.
! If `opt(1)` is 2, block `(p, q)` uses the derivative `q` of the test
! function and the derivative `p` of the trial function.
!
! Formula:
!   $$ A^{pq}_{IJab} = \int k \, \partial_p (N^I T^a) \,
!   \partial_q (N^J T^b) \, d\Omega \, dt $$
!
! Examples
!
! - [test 6](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_6.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_14(test, trial, k, krank, &
    & opt) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: k
    !! coefficient, a scalar
    TYPE(FEVariableScalar_), INTENT( IN ) :: krank
    !! tag that selects a scalar `k`, use `TypeFEVariableScalar`
    INTEGER( I4B ), INTENT( IN ) :: opt(1)
    !! block layout, 1 or 2; a debug build stops on any other value
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_14
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_14
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a vector coefficient, in
!   block layout
!
! Returns the space-time diffusion matrix of an element in block form.
! The coefficient `k` is a vector field with `nsd` components, where
! `nsd` is the number of space dimensions.
! The routine interpolates it at the quadrature points of `trial`.
!
! The result is `ans(I, J, a, b)`.
! The last two extents are the numbers of time shape functions.
! The first two extents depend on `opt(1)`.
! 1. If `opt(1)` is 1, `ans` has `nsd` row blocks and one column block.
! 2. If `opt(1)` is 2, `ans` has one row block and `nsd` column blocks.
!
! Block `p` is the scalar diffusion matrix weighted by the component
! `k_p` of the coefficient.
!
! Formula:
!   $$ A^{p}_{IJab} = \int k_p \, \nabla (N^I T^a) \cdot
!   \nabla (N^J T^b) \, d\Omega \, dt $$
!
! Examples
!
! - [test 7](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_7.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_15(test, trial, k, krank, &
    & opt) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: k
    !! coefficient, a vector
    TYPE(FEVariableVector_), INTENT( IN ) :: krank
    !! tag that selects a vector `k`, use `TypeFEVariableVector`
    INTEGER( I4B ), INTENT( IN ) :: opt(1)
    !! block layout, 1 or 2; a debug build stops on any other value
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_15
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_15
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with two scalar coefficients, in
!   block layout
!
! Returns the space-time diffusion matrix of an element in block form.
! Both coefficients `c1` and `c2` are scalar fields.
! The routine interpolates them at the quadrature points of `trial`.
! It multiplies them to get one scalar coefficient.
!
! The result is `ans(I, J, a, b)`.
! The first two extents are `nsd` times the number of space shape
! functions, where `nsd` is the number of space dimensions.
! The last two extents are the numbers of time shape functions.
! The matrix has `nsd` by `nsd` blocks, one for each pair of
! derivative directions `p` and `q`.
!
! The value `opt(1)` selects the layout.
! If `opt(1)` is 1, block `(p, q)` uses the derivative `p` of the test
! function and the derivative `q` of the trial function.
! If `opt(1)` is 2, block `(p, q)` uses the derivative `q` of the test
! function and the derivative `p` of the trial function.
!
! Formula:
!   $$ A^{pq}_{IJab} = \int c_1 c_2 \, \partial_p (N^I T^a) \,
!   \partial_q (N^J T^b) \, d\Omega \, dt $$
!
! Examples
!
! - [test 6](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_6.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_16(test, trial, c1, c2, &
    & c1rank, c2rank, opt) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a scalar
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a scalar
    TYPE(FEVariableScalar_), INTENT( IN ) :: c1rank
    !! tag that selects a scalar `c1`, use `TypeFEVariableScalar`
    TYPE(FEVariableScalar_), INTENT( IN ) :: c2rank
    !! tag that selects a scalar `c2`, use `TypeFEVariableScalar`
    INTEGER( I4B ), INTENT( IN ) :: opt(1)
    !! block layout, 1 or 2; a debug build stops on any other value
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_16
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_16
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          STDiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-17
! summary: Space-time diffusion matrix with a scalar and a vector
!   coefficient, in block layout
!
! Returns the space-time diffusion matrix of an element in block form.
! The coefficient `c1` is a scalar field.
! The coefficient `c2` is a vector field with `nsd` components, where
! `nsd` is the number of space dimensions.
! The routine interpolates both at the quadrature points of `trial`.
!
! The result is `ans(I, J, a, b)`.
! The last two extents are the numbers of time shape functions.
! The first two extents depend on `opt(1)`.
! 1. If `opt(1)` is 1, `ans` has `nsd` row blocks and one column block.
! 2. If `opt(1)` is 2, `ans` has one row block and `nsd` column blocks.
!
! Block `p` is the scalar diffusion matrix weighted by `c1` and by the
! component `c2_p` of the vector.
!
! Formula:
!   $$ A^{p}_{IJab} = \int c_1 c_{2,p} \, \nabla (N^I T^a) \cdot
!   \nabla (N^J T^b) \, d\Omega \, dt $$
!
! Examples
!
! - [test 7](|base|STDiffusionMatrix/examples/STDiffusionMatrix_test_7.F90)
!
! See also: [[STDiffusionMatrix]]

INTERFACE
  MODULE PURE FUNCTION mat4_STDiffusionMatrix_17(test, trial, c1, c2, &
    & c1rank, c2rank, opt) RESULT(ans)
    CLASS(STElemshapeData_), INTENT(IN) :: test(:)
    !! shape data of the test function, one entry per time point
    CLASS(STElemshapeData_), INTENT(IN) :: trial(:)
    !! shape data of the trial function, one entry per time point
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first coefficient, a scalar
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second coefficient, a vector
    TYPE(FEVariableScalar_), INTENT( IN ) :: c1rank
    !! tag that selects a scalar `c1`, use `TypeFEVariableScalar`
    TYPE(FEVariableVector_), INTENT( IN ) :: c2rank
    !! tag that selects a vector `c2`, use `TypeFEVariableVector`
    INTEGER( I4B ), INTENT( IN ) :: opt(1)
    !! block layout, 1 or 2; a debug build stops on any other value
    REAL(DFP), ALLOCATABLE :: ans(:, :, :, :)
    !! space-time diffusion matrix
  END FUNCTION mat4_STDiffusionMatrix_17
END INTERFACE

INTERFACE STDiffusionMatrix
  MODULE PROCEDURE mat4_STDiffusionMatrix_17
END INTERFACE STDiffusionMatrix

!----------------------------------------------------------------------------
!                                                          DiffusionMatrix
!----------------------------------------------------------------------------

END MODULE STDiffusionMatrix_Method
