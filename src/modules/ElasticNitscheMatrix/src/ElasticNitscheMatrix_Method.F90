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

MODULE ElasticNitscheMatrix_Method
USE BaseType
USE GlobalData
IMPLICIT NONE
PRIVATE

PUBLIC :: ElasticNitscheMatrix
PUBLIC :: ElasticNitscheMatrixNormal
PUBLIC :: ElasticNitscheMatrixTangent

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along `evec`, with
!   `lambda`, `mu` and `evec` given as `FEVariable_`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The matrix couples the test function with the traction of the trial
! function along the direction `evec`.
!
! This version interpolates `lambda`, `mu` and `evec` to the quadrature
! points of `trial`. It then calls [[ElasticNitscheMatrix1d]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! See also: [[ElasticNitscheMatrix1d]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1a(test, trial, lambda, mu, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function, it also holds the normal
    CLASS(FEVariable_), INTENT(IN) :: lambda
    !! first Lame parameter
    CLASS(FEVariable_), INTENT(IN) :: mu
    !! second Lame parameter (shear modulus)
    CLASS(FEVariable_), INTENT(IN) :: evec
    !! direction vector
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1a
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1a
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along `evec`, with
!   constant `lambda` and `mu` and `evec` as `FEVariable_`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The Lame parameters are constant over the element.
!
! This version interpolates `evec` to the quadrature points of `trial`.
! It then calls [[ElasticNitscheMatrix1e]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrix1d]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1b(test, trial, lambda, mu, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: evec
    !! direction vector
    REAL(DFP), INTENT(IN) :: lambda, mu
    !! constant Lame parameters
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1b
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1b
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along `evec`, with
!   `lambda` and `mu` at quadrature points and `evec` as `FEVariable_`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
!
! This version interpolates `evec` to the quadrature points of `trial`.
! It then calls [[ElasticNitscheMatrix1d]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrix1d]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1c(test, trial, lambda, mu, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: evec
    !! direction vector
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at each quadrature point
    REAL(DFP), INTENT(IN) :: mu(:)
    !! second Lame parameter at each quadrature point
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1c
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1c
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along `evec`, with
!   `lambda`, `mu` and `evec` given at quadrature points.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The matrix couples the test function with the traction of the trial
! function along the direction `evec`. This is the core version. The other
! `evec` versions prepare their input and call it.
!
! The normal `n` and the shape function gradients come from `trial`.
! The stress is `sigma(u) = lambda div(u) I + mu (grad(u) + grad(u)^T)`.
! The weight of each quadrature point is the product of the weight,
! the Jacobian and the thickness stored in `trial`.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Formula:
!   $$ A_{(i-1)n_1+I,\,(k-1)n_2+J} = \sum_q w_q e_i N_I \,
!   \left(e \cdot \sigma(N_J e_k)\, n\right) $$
!
! Examples
!
! - [test 1](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_1.F90)
!
! See also: [[ElasticNitscheMatrix1a]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1d(test, trial, lambda, mu, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: evec(:, :)
    !! direction vector at each quadrature point, size (nsd, nips)
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at each quadrature point
    REAL(DFP), INTENT(IN) :: mu(:)
    !! second Lame parameter at each quadrature point
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1d
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1d
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along `evec`, with
!   constant `lambda` and `mu` and `evec` at quadrature points.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The Lame parameters are constant over the element.
! The formula is the one of [[ElasticNitscheMatrix1d]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrix1d]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1e(test, trial, lambda, mu, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: evec(:, :)
    !! direction vector at each quadrature point, size (nsd, nips)
    REAL(DFP), INTENT(IN) :: lambda, mu
    !! constant Lame parameters
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1e
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1e
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along a constant
!   vector `evec`, with constant `lambda` and `mu`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The direction `evec` and the Lame parameters are the same at all
! quadrature points.
!
! This version copies `evec` to every quadrature point. It then calls
! [[ElasticNitscheMatrix1e]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Examples
!
! - [test 1](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_1.F90)
!
! See also: [[ElasticNitscheMatrix1d]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1f(test, trial, lambda, mu, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: evec(:)
    !! constant direction vector, size nsd
    REAL(DFP), INTENT(IN) :: lambda, mu
    !! constant Lame parameters
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1f
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1f
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along a constant
!   vector `evec`, with `lambda` and `mu` at quadrature points.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The direction `evec` is the same at all quadrature points.
!
! This version copies `evec` to every quadrature point. It then calls
! [[ElasticNitscheMatrix1d]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrix1d]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1g(test, trial, lambda, mu, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: evec(:)
    !! constant direction vector, size nsd
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at each quadrature point
    REAL(DFP), INTENT(IN) :: mu(:)
    !! second Lame parameter at each quadrature point
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1g
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1g
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along a coordinate
!   axis, with `lambda` and `mu` at quadrature points.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The direction is the unit vector `e_dim` of the coordinate axis `dim`.
! The result is the same as [[ElasticNitscheMatrix1d]] with
! `evec = e_dim`.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Examples
!
! - [test 2](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_2.F90)
! - [test 6](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_6.F90)
!
! See also: [[ElasticNitscheMatrix1d]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1h(test, trial, lambda, mu, dim) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the direction vector, 1, 2 or 3 for `e1`, `e2` or `e3`
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at each quadrature point
    REAL(DFP), INTENT(IN) :: mu(:)
    !! second Lame parameter at each quadrature point
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1h
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1h
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along a coordinate
!   axis, with constant `lambda` and `mu`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The direction is the unit vector `e_dim` of the coordinate axis `dim`.
! The Lame parameters are constant over the element.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrix1h]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1i(test, trial, lambda, mu, dim) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the direction vector, 1, 2 or 3 for `e1`, `e2` or `e3`
    REAL(DFP), INTENT(IN) :: lambda
    !! constant first Lame parameter
    REAL(DFP), INTENT(IN) :: mu
    !! constant second Lame parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1i
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1i
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the elastic traction along a coordinate
!   axis, with `lambda` and `mu` given as `FEVariable_`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The direction is the unit vector `e_dim` of the coordinate axis `dim`.
!
! This version interpolates `lambda` and `mu` to the quadrature points
! of `trial`. It then calls [[ElasticNitscheMatrix1h]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrix1h]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix1j(test, trial, lambda, mu, dim) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the direction vector, 1, 2 or 3 for `e1`, `e2` or `e3`
    TYPE(FEVariable_), INTENT(IN) :: lambda
    !! first Lame parameter
    TYPE(FEVariable_), INTENT(IN) :: mu
    !! second Lame parameter (shear modulus)
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix1j
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix1j
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the full elastic traction, with constant
!   `lambda` and `mu`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The matrix couples the test function with the full traction of the
! trial function. The traction is `sigma(u) n`, where `n` is the
! boundary normal stored in `trial`.
!
! The Lame parameters are constant over the element.
! The argument `isNoSlip` only selects this overload. The routine
! ignores its value.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Formula:
!   $$ A_{(i-1)n_1+I,\,(j-1)n_2+J} = \sum_q w_q N_I \,
!   \left(\sigma(N_J e_j)\, n\right)_i $$
!
! Examples
!
! - [test 3](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_3.F90)
!
! See also: [[ElasticNitscheMatrix2b]]

INTERFACE
MODULE PURE FUNCTION ElasticNitscheMatrix2a(test, trial, lambda, mu, isNoSlip)&
                                                                 & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: lambda, mu
    !! constant Lame parameters
    LOGICAL(LGT), INTENT(IN) :: isNoSlip
    !! dummy argument, only selects this overload, the routine never reads it
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix2a
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix2a
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the full elastic traction, with `lambda` and
!   `mu` given as `FEVariable_`.
!
! Returns the Nitsche matrix for linear elasticity on a boundary.
! The matrix couples the test function with the full traction of the
! trial function. The traction is `sigma(u) n`, where `n` is the
! boundary normal stored in `trial`.
!
! Each Lame parameter can be constant or vary in space. If it is nodal,
! the routine interpolates it to the quadrature points of `trial`.
! The formula is the one of [[ElasticNitscheMatrix2a]], with `lambda`
! and `mu` taken at each quadrature point.
!
! The argument `isNoSlip` only selects this overload. The routine
! ignores its value.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Examples
!
! - [test 3](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_3.F90)
!
! See also: [[ElasticNitscheMatrix2a]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix2b(test, trial, lambda, mu, isNoSlip)&
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: lambda, mu
    !! first and second Lame parameters
    LOGICAL(LGT), INTENT(IN) :: isNoSlip
    !! dummy argument, only selects this overload, the routine never reads it
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrix2b
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix2b
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                              ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along `evec`, with `alpha` and `evec`
!   given as `FEVariable_`.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the direction `evec`.
!
! This version interpolates `alpha` and `evec` to the quadrature points
! of `trial`. It then calls [[ElasticNitscheMatrix3c]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Examples
!
! - [test 4](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_4.F90)
!
! See also: [[ElasticNitscheMatrix3c]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3a(test, trial, alpha, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: alpha
    !! penalty parameter
    CLASS(FEVariable_), INTENT(IN) :: evec
    !! direction vector
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3a
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3a
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along `evec`, with constant `alpha` and
!   `evec` given as `FEVariable_`.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the direction `evec`.
!
! This version interpolates `evec` to the quadrature points of `trial`.
! It then calls [[ElasticNitscheMatrix3d]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Examples
!
! - [test 4](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_4.F90)
!
! See also: [[ElasticNitscheMatrix3c]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3b(test, trial, alpha, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: evec
    !! direction vector
    REAL(DFP), INTENT(IN) :: alpha
    !! constant penalty parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3b
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3b
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                              ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along `evec`, with `alpha` and `evec`
!   given at quadrature points.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the direction `evec`. This is the core version. The
! other `evec` versions prepare their input and call it.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
! The weight `w_q` of a quadrature point is the product of the weight,
! the Jacobian and the thickness stored in `trial`.
!
! Formula:
!   $$ A_{(i-1)n_1+I,\,(j-1)n_2+J} = \sum_q w_q \alpha_q e_i e_j
!   N_I N_J $$
!
! Examples
!
! - [test 4](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_4.F90)
!
! See also: [[ElasticNitscheMatrix3a]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3c(test, trial, alpha, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty parameter at each quadrature point
    REAL(DFP), INTENT(IN) :: evec(:, :)
    !! direction vector at each quadrature point, size (nsd, nips)
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3c
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3c
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                              ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along `evec`, with constant `alpha` and
!   `evec` at quadrature points.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the direction `evec`.
! The formula is the one of [[ElasticNitscheMatrix3c]], with the same
! `alpha` at all quadrature points.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Examples
!
! - [test 4](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_4.F90)
!
! See also: [[ElasticNitscheMatrix3c]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3d(test, trial, alpha, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: alpha
    !! constant penalty parameter
    REAL(DFP), INTENT(IN) :: evec(:, :)
    !! direction vector at each quadrature point, size (nsd, nips)
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3d
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3d
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                              ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along a constant vector `evec`, with
!   constant `alpha`.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the direction `evec`.
! The direction and `alpha` are the same at all quadrature points.
! The formula is the one of [[ElasticNitscheMatrix3c]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Examples
!
! - [test 4](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_4.F90)
!
! See also: [[ElasticNitscheMatrix3c]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3e(test, trial, alpha, evec) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: alpha
    !! constant penalty parameter
    REAL(DFP), INTENT(IN) :: evec(:)
    !! constant direction vector, size nsd
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3e
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3e
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                              ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along a coordinate axis, with `alpha`
!   given as `FEVariable_`.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the axis `dim`.
!
! This version interpolates `alpha` to the quadrature points of `trial`.
! It then calls [[ElasticNitscheMatrix3h]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Examples
!
! - [test 5](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_5.F90)
!
! See also: [[ElasticNitscheMatrix3h]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3f(test, trial, alpha, dim) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: alpha
    !! penalty parameter
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the direction vector, 1, 2 or 3 for `e1`, `e2` or `e3`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3f
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3f
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                               ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along a coordinate axis, with constant
!   `alpha`.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the axis `dim`.
! Only the diagonal block `(dim, dim)` is not zero.
! The formula is the one of [[ElasticNitscheMatrix3h]], with the same
! `alpha` at all quadrature points.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
!
! Examples
!
! - [test 5](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_5.F90)
!
! See also: [[ElasticNitscheMatrix3h]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3g(test, trial, alpha, dim) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: alpha
    !! constant penalty parameter
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the direction vector, 1, 2 or 3 for `e1`, `e2` or `e3`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3g
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3g
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                              ElasticNitscheMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche penalty matrix along a coordinate axis, with `alpha`
!   at quadrature points.
!
! Returns the penalty matrix of Nitsche's method for the displacement
! component along the axis `dim`.
! The direction is the unit vector `e_dim`. Only the diagonal block
! `(dim, dim)` is not zero.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
! The weight `w_q` of a quadrature point is the product of the weight,
! the Jacobian and the thickness stored in `trial`.
!
! Formula:
!   $$ A_{(dim-1)n_1+I,\,(dim-1)n_2+J} = \sum_q w_q \alpha_q
!   N_I N_J $$
!
! Examples
!
! - [test 5](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrix_test_5.F90)
!
! See also: [[ElasticNitscheMatrix3c]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrix3h(test, trial, alpha, dim) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape data of the test and trial functions
    REAL(DFP), INTENT(IN) :: alpha(:)
    !! penalty parameter at each quadrature point
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the direction vector, 1, 2 or 3 for `e1`, `e2` or `e3`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! penalty matrix
  END FUNCTION ElasticNitscheMatrix3h
END INTERFACE

INTERFACE ElasticNitscheMatrix
  MODULE PROCEDURE ElasticNitscheMatrix3h
END INTERFACE ElasticNitscheMatrix

!----------------------------------------------------------------------------
!                                        ElasticNitscheMatrixNormal@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the normal traction, with `lambda` and `mu`
!   given at each quadrature point.
!
! Returns the Nitsche matrix of the elastic traction along the boundary
! normal `n`. The routine reads the normal from `trial%normal`.
!
! At each quadrature point the routine uses the tensor
! `lambda I + 2 mu n n^T`. It multiplies this tensor with the gradient
! of the trial shape functions. It then weights the result with
! `trial%Ws * trial%Js * trial%Thickness` and with the test shape
! functions.
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
! The value `nsd` is `trial%nsd`.
!
! Examples
!
! - [test 1](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrixNormal_test_1.F90)
!
! See also: [[ElasticNitscheMatrixNormal1b]],
! [[ElasticNitscheMatrixNormal1c]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrixNormal1a(test, trial, lambda, mu) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function, it holds the normal
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at each quadrature point
    REAL(DFP), INTENT(IN) :: mu(:)
    !! second Lame parameter at each quadrature point
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrixNormal1a
END INTERFACE

INTERFACE ElasticNitscheMatrixNormal
  MODULE PROCEDURE ElasticNitscheMatrixNormal1a
END INTERFACE ElasticNitscheMatrixNormal

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrixNormal@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the normal traction, with constant `lambda`
!   and `mu`.
!
! Returns the Nitsche matrix of the elastic traction along the boundary
! normal `n`. The routine reads the normal from `trial%normal`.
!
! The Lame parameters are constant over the element.
! The formula is the one of [[ElasticNitscheMatrixNormal1a]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
! The value `nsd` is `trial%nsd`.
!
! Examples
!
! - [test 1](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrixNormal_test_1.F90)
!
! See also: [[ElasticNitscheMatrixNormal1a]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrixNormal1b(test, trial, lambda, mu) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function, it holds the normal
    REAL(DFP), INTENT(IN) :: lambda
    !! constant first Lame parameter
    REAL(DFP), INTENT(IN) :: mu
    !! constant second Lame parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrixNormal1b
END INTERFACE

INTERFACE ElasticNitscheMatrixNormal
  MODULE PROCEDURE ElasticNitscheMatrixNormal1b
END INTERFACE ElasticNitscheMatrixNormal

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrixNormal@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the normal traction, with `lambda` and `mu`
!   given as `FEVariable_`.
!
! Returns the Nitsche matrix of the elastic traction along the boundary
! normal `n`. The routine reads the normal from `trial%normal`.
!
! Each Lame parameter can be constant or vary in space. The routine
! interpolates it to the quadrature points of `trial`. It then uses
! [[ElasticNitscheMatrixNormal1a]].
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! Here `nns1` and `nns2` count the shape functions of `test` and `trial`.
! The value `nsd` is `trial%nsd`.
!
! Examples
!
! - [test 1](|base|ElasticNitscheMatrix/examples/ElasticNitscheMatrixNormal_test_1.F90)
!
! See also: [[ElasticNitscheMatrixNormal1a]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrixNormal1c(test, trial, lambda, mu) &
    & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function, it holds the normal
    TYPE(FEVariable_), INTENT(IN) :: lambda
    !! first Lame parameter
    TYPE(FEVariable_), INTENT(IN) :: mu
    !! second Lame parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrixNormal1c
END INTERFACE

INTERFACE ElasticNitscheMatrixNormal
  MODULE PROCEDURE ElasticNitscheMatrixNormal1c
END INTERFACE ElasticNitscheMatrixNormal

!----------------------------------------------------------------------------
!                                        ElasticNitscheMatrixTangent@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the tangential traction, with `mu` given at
!   each quadrature point.
!
! Declares the Nitsche matrix of the elastic traction along the boundary
! tangent, with `mu` at each quadrature point.
!
! @warning
! The submodule `MatrixTangent` has no active implementation of this
! routine. A call fails at link time.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrixTangent1b]],
! [[ElasticNitscheMatrixTangent1c]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrixTangent1a(test, trial, mu, &
    & jacobian) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function
    REAL(DFP), INTENT(IN) :: mu(:)
    !! second Lame parameter at each quadrature point
    REAL(DFP), INTENT(IN) :: jacobian(:, :, :)
    !! jacobian
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrixTangent1a
END INTERFACE

INTERFACE ElasticNitscheMatrixTangent
  MODULE PROCEDURE ElasticNitscheMatrixTangent1a
END INTERFACE ElasticNitscheMatrixTangent

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrixTangent@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the tangential traction, with constant `mu`.
!
! Declares the Nitsche matrix of the elastic traction along the boundary
! tangent, with a constant `mu`.
!
! @warning
! The submodule `MatrixTangent` has no active implementation of this
! routine. A call fails at link time.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrixTangent1a]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrixTangent1b(test, trial, mu) &
         & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function
    REAL(DFP), INTENT(IN) :: mu
    !! constant second Lame parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrixTangent1b
END INTERFACE

INTERFACE ElasticNitscheMatrixTangent
  MODULE PROCEDURE ElasticNitscheMatrixTangent1b
END INTERFACE ElasticNitscheMatrixTangent

!----------------------------------------------------------------------------
!                                         ElasticNitscheMatrixTangent@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Nitsche matrix of the tangential traction, with `mu` given as
!   `FEVariable_`.
!
! Declares the Nitsche matrix of the elastic traction along the boundary
! tangent, with `mu` given as a `FEVariable_`.
!
! @warning
! The submodule `MatrixTangent` has no active implementation of this
! routine. A call fails at link time.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - matrix of size (nns1*nsd, nns2*nsd)
!
! See also: [[ElasticNitscheMatrixTangent1a]]

INTERFACE
  MODULE PURE FUNCTION ElasticNitscheMatrixTangent1c(test, trial, mu) &
          & RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape data of the trial function
    TYPE(FEVariable_), INTENT(IN) :: mu
    !! second Lame parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Nitsche matrix
  END FUNCTION ElasticNitscheMatrixTangent1c
END INTERFACE

INTERFACE ElasticNitscheMatrixTangent
  MODULE PROCEDURE ElasticNitscheMatrixTangent1c
END INTERFACE ElasticNitscheMatrixTangent

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ElasticNitscheMatrix_Method
