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

MODULE StiffnessMatrix_Method
USE BaseType, ONLY: ElemshapeData_
USE BaseType, ONLY: FEVariable_
USE GlobalData, ONLY: DFP, LGT, I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: StiffnessMatrix
PUBLIC :: StiffnessMatrix_

!----------------------------------------------------------------------------
!                                     StiffnessMatrix@StiffnessMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Stiffness matrix from a Voigt tangent given as `FEVariable_`
!
! This function returns the element stiffness matrix for a linear
! elastic material.
! The material tangent `Cijkl` is a Voigt matrix stored in a
! `FEVariable_`.
! It can be constant or vary over the quadrature points.
!
! The result has `test%nns * test%nsd` rows and `trial%nns * trial%nsd`
! columns.
! Rows and columns run by component first, then by node.
!
! The function allocates `ans`.
! Use [[StiffnessMatrix_]] to fill a preallocated matrix.
!
! Examples
!
! - [test 4](|base|StiffnessMatrix/examples/StiffnessMatrix_test_4.F90)
!
! See also: [[StiffnessMatrix_]]

INTERFACE StiffnessMatrix
  MODULE PURE FUNCTION obj_StiffnessMatrix1(test, trial, Cijkl) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: Cijkl
    !! Voigt tangent, a matrix of size `nv` by `nv` at each point,
    !! with `nv = nsd * (nsd + 1) / 2`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! stiffness matrix, allocated with the size given above
  END FUNCTION obj_StiffnessMatrix1
END INTERFACE StiffnessMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-02-28
! summary: Stiffness matrix from a Voigt tangent given as `FEVariable_`
!
! This routine writes the element stiffness matrix into a preallocated
! matrix `ans`.
! It does not allocate memory.
! The material tangent `Cijkl` is a Voigt matrix stored in a
! `FEVariable_`.
! It can be constant or vary over the quadrature points.
!
! The routine sets `ans(1:nrow, 1:ncol)` to zero first.
! Then it fills that block.
! It leaves the rest of `ans` unchanged.
!
! Examples
!
! - [test 4](|base|StiffnessMatrix/examples/StiffnessMatrix_test_4.F90)
!
! See also: [[StiffnessMatrix]]

INTERFACE StiffnessMatrix_
  MODULE PURE SUBROUTINE obj_StiffnessMatrix1_(test, trial, Cijkl, &
                                               nrow, ncol, ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: Cijkl
    !! Voigt tangent, a matrix of size `nv` by `nv` at each point,
    !! with `nv = nsd * (nsd + 1) / 2`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`,
    !! `test%nns * test%nsd` and `trial%nns * trial%nsd`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! stiffness matrix, its size must be at least `nrow` by `ncol`
  END SUBROUTINE obj_StiffnessMatrix1_
END INTERFACE StiffnessMatrix_

!----------------------------------------------------------------------------
!                                     StiffnessMatrix@StiffnessMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Stiffness matrix from the Lame parameters as `FEVariable_`
!
! This function returns the element stiffness matrix for an isotropic
! linear elastic material.
! The parameters `lambda` and `mu` are `FEVariable_` objects.
! They can be constant or vary over the quadrature points.
!
! By default `lambda` is the first Lame parameter and `mu` is the shear
! modulus.
! Set `isLambdaYoungsModulus` to `.TRUE.` to pass Young's modulus in
! `lambda`.
! The function then converts it to the Lame parameter using `mu`.
!
! The result has `test%nns * test%nsd` rows and `trial%nns * trial%nsd`
! columns.
! Rows and columns run by component first, then by node.
!
! The function allocates `ans`.
! Use [[StiffnessMatrix_]] to fill a preallocated matrix.
!
! Changes:
!   - 2026-12-11: Default of `isLambdaYoungsModulus` is now `.FALSE.`
!
! Examples
!
! - [test 4](|base|StiffnessMatrix/examples/StiffnessMatrix_test_4.F90)
! - [test 6](|base|StiffnessMatrix/examples/StiffnessMatrix_test_6.F90)
!
! See also: [[StiffnessMatrix_]]

INTERFACE StiffnessMatrix
  MODULE PURE FUNCTION obj_StiffnessMatrix2( &
    test, trial, lambda, mu, isLambdaYoungsModulus) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: lambda, mu
    !! two elastic parameters, `mu` is the shear modulus
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLambdaYoungsModulus
    !! if true, `lambda` is Young's modulus; default is `.FALSE.`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! stiffness matrix, allocated with the size given above
  END FUNCTION obj_StiffnessMatrix2
END INTERFACE StiffnessMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Stiffness matrix from the Lame parameters as `FEVariable_`
!
! This routine writes the element stiffness matrix of an isotropic
! linear elastic material into a preallocated matrix `ans`.
! It does not allocate `ans`.
! The parameters `lambda` and `mu` are `FEVariable_` objects.
! They can be constant or vary over the quadrature points.
!
! By default `lambda` is the first Lame parameter and `mu` is the shear
! modulus.
! Set `isLambdaYoungsModulus` to `.TRUE.` to pass Young's modulus in
! `lambda`.
! The routine then converts it to the Lame parameter using `mu`.
!
! The routine sets `ans(1:nrow, 1:ncol)` to zero first.
! Then it fills that block.
! It leaves the rest of `ans` unchanged.
!
! Changes:
!   - 2026-12-11: Default of `isLambdaYoungsModulus` is now `.FALSE.`
!
! Examples
!
! - [test 4](|base|StiffnessMatrix/examples/StiffnessMatrix_test_4.F90)
! - [test 6](|base|StiffnessMatrix/examples/StiffnessMatrix_test_6.F90)
!
! See also: [[StiffnessMatrix]]

INTERFACE StiffnessMatrix_
  MODULE PURE SUBROUTINE obj_StiffnessMatrix2_( &
    test, trial, lambda, mu, isLambdaYoungsModulus, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    CLASS(FEVariable_), INTENT(IN) :: lambda, mu
    !! two elastic parameters, `mu` is the shear modulus
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isLambdaYoungsModulus
    !! if true, `lambda` is Young's modulus; default is `.FALSE.`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! stiffness matrix, its size must be at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`,
    !! `test%nns * test%nsd` and `trial%nns * trial%nsd`
  END SUBROUTINE obj_StiffnessMatrix2_
END INTERFACE StiffnessMatrix_

!----------------------------------------------------------------------------
!                                     StiffnessMatrix@StiffnessMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Stiffness matrix from constant Lame parameters
!
! This function returns the element stiffness matrix for an isotropic
! linear elastic material with constant `lambda` and `mu`.
! Here `lambda` is the first Lame parameter and `mu` is the shear
! modulus.
!
! The result has `test%nns * test%nsd` rows and `trial%nns * trial%nsd`
! columns.
! Rows and columns run by component first, then by node.
!
! The function allocates `ans`.
! Use [[StiffnessMatrix_]] to fill a preallocated matrix.
!
! Examples
!
! - [test 2](|base|StiffnessMatrix/examples/StiffnessMatrix_test_2.F90)
!
! See also: [[StiffnessMatrix_]]

INTERFACE StiffnessMatrix
  MODULE PURE FUNCTION obj_StiffnessMatrix3(test, trial, lambda, &
                                            mu) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    REAL(DFP), INTENT(IN) :: lambda, mu
    !! first Lame parameter and shear modulus, both constant
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! stiffness matrix, allocated with the size given above
  END FUNCTION obj_StiffnessMatrix3
END INTERFACE StiffnessMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Stiffness matrix from constant Lame parameters
!
! This routine writes the element stiffness matrix of an isotropic
! linear elastic material into a preallocated matrix `ans`.
! The parameters `lambda` and `mu` are constant.
! `lambda` is the first Lame parameter and `mu` is the shear modulus.
! The routine does not allocate `ans`.
!
! The routine sets `ans(1:nrow, 1:ncol)` to zero first.
! Then it fills that block.
! It leaves the rest of `ans` unchanged.
!
! Examples
!
! - [test 2](|base|StiffnessMatrix/examples/StiffnessMatrix_test_2.F90)
! - [test 3](|base|StiffnessMatrix/examples/StiffnessMatrix_test_3.F90)
!
! See also: [[StiffnessMatrix]]

INTERFACE StiffnessMatrix_
  MODULE PURE SUBROUTINE obj_StiffnessMatrix3_(test, trial, lambda, &
                                               mu, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    REAL(DFP), INTENT(IN) :: lambda, mu
    !! first Lame parameter and shear modulus, both constant
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! stiffness matrix, its size must be at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`,
    !! `test%nns * test%nsd` and `trial%nns * trial%nsd`
  END SUBROUTINE obj_StiffnessMatrix3_
END INTERFACE StiffnessMatrix_

!----------------------------------------------------------------------------
!                                     StiffnessMatrix@StiffnessMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Stiffness matrix from a constant Voigt tangent
!
! This function returns the element stiffness matrix for a linear
! elastic material with a constant material tangent.
! `Cijkl` is a Voigt matrix of size at least `nv` by `nv`, with
! `nv = nsd * (nsd + 1) / 2`.
! The Voigt order is `[11]` in 1D, `[11, 22, 12]` in 2D and
! `[11, 22, 33, 12, 23, 13]` in 3D.
!
! The result has `test%nns * test%nsd` rows and `trial%nns * trial%nsd`
! columns.
! Rows and columns run by component first, then by node.
!
! The function allocates `ans`.
! Use [[StiffnessMatrix_]] to fill a preallocated matrix.
!
! Examples
!
! - [test 2](|base|StiffnessMatrix/examples/StiffnessMatrix_test_2.F90)
!
! See also: [[StiffnessMatrix_]]

INTERFACE StiffnessMatrix
  MODULE PURE FUNCTION obj_StiffnessMatrix4(test, trial, Cijkl) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    REAL(DFP), INTENT(IN) :: Cijkl(:, :)
    !! constant Voigt tangent, size at least `nv` by `nv`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! stiffness matrix, allocated with the size given above
  END FUNCTION obj_StiffnessMatrix4
END INTERFACE StiffnessMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Stiffness matrix from a constant Voigt tangent
!
! This routine writes the element stiffness matrix into a preallocated
! matrix `ans`.
! It does not allocate `ans`.
! `Cijkl` is a constant Voigt matrix of size at least `nv` by `nv`,
! with `nv = nsd * (nsd + 1) / 2`.
! The Voigt order is `[11]` in 1D, `[11, 22, 12]` in 2D and
! `[11, 22, 33, 12, 23, 13]` in 3D.
!
! The routine sets `ans(1:nrow, 1:ncol)` to zero first.
! Then it fills that block.
! It leaves the rest of `ans` unchanged.
!
! Changes:
!   - 2026-12-11: Sets the block to zero instead of adding to old values
!
! Examples
!
! - [test 2](|base|StiffnessMatrix/examples/StiffnessMatrix_test_2.F90)
! - [test 5](|base|StiffnessMatrix/examples/StiffnessMatrix_test_5.F90)
!
! See also: [[StiffnessMatrix]]

INTERFACE StiffnessMatrix_
  MODULE PURE SUBROUTINE obj_StiffnessMatrix4_(test, trial, Cijkl, ans, &
                                               nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    REAL(DFP), INTENT(IN) :: Cijkl(:, :)
    !! constant Voigt tangent, size at least `nv` by `nv`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! stiffness matrix, its size must be at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`,
    !! `test%nns * test%nsd` and `trial%nns * trial%nsd`
  END SUBROUTINE obj_StiffnessMatrix4_
END INTERFACE StiffnessMatrix_

!----------------------------------------------------------------------------
!                                                    StiffnessMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-12
! summary: Stiffness matrix from Lame parameters at quadrature points
!
! This function returns the element stiffness matrix for an isotropic
! linear elastic material.
! `lambda` and `mu` hold one value per quadrature point.
! Here `lambda` is the first Lame parameter and `mu` is the shear
! modulus.
!
! The result has `test%nns * test%nsd` rows and `trial%nns * trial%nsd`
! columns.
! Rows and columns follow the component-first order of the other methods.
!
! The function allocates `ans`.
! Use [[StiffnessMatrix_]] to fill a preallocated matrix.
!
! Examples
!
! - [test 3](|base|StiffnessMatrix/examples/StiffnessMatrix_test_3.F90)
!
! See also: [[StiffnessMatrix_]]

INTERFACE StiffnessMatrix
  MODULE PURE FUNCTION obj_StiffnessMatrix5(test, trial, lambda, mu) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at the quadrature points,
    !! size `trial%nips`
    REAL(DFP), INTENT(IN) :: mu(:)
    !! shear modulus at the quadrature points, size `trial%nips`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! stiffness matrix, allocated with the size given above
  END FUNCTION obj_StiffnessMatrix5
END INTERFACE StiffnessMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-03-05
! summary: Stiffness matrix from Lame parameters at quadrature points
!
! This routine writes the element stiffness matrix of an isotropic
! linear elastic material into a preallocated matrix `ans`.
! `lambda` and `mu` hold one value per quadrature point.
! Here `lambda` is the first Lame parameter and `mu` is the shear
! modulus.
!
! The routine sets `ans(1:nrow, 1:ncol)` to zero first.
! Then it fills that block.
! It leaves the rest of `ans` unchanged.
!
! The routine allocates a work matrix on each call.
! The version with `tempMat` avoids this.
!
! Examples
!
! - [test 3](|base|StiffnessMatrix/examples/StiffnessMatrix_test_3.F90)
!
! See also: [[StiffnessMatrix]]

INTERFACE StiffnessMatrix_
  MODULE PURE SUBROUTINE obj_StiffnessMatrix5_(test, trial, lambda, mu, &
                                               ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at the quadrature points,
    !! size `trial%nips`
    REAL(DFP), INTENT(IN) :: mu(:)
    !! shear modulus at the quadrature points, size `trial%nips`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! stiffness matrix, its size must be at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`,
    !! `test%nns * test%nsd` and `trial%nns * trial%nsd`
  END SUBROUTINE obj_StiffnessMatrix5_
END INTERFACE StiffnessMatrix_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-11
! summary: Stiffness matrix from Lame parameters, with a work matrix
!
! This routine writes the element stiffness matrix of an isotropic
! linear elastic material into a preallocated matrix `ans`.
! `lambda` and `mu` hold one value per quadrature point.
! Here `lambda` is the first Lame parameter and `mu` is the shear
! modulus.
!
! The caller supplies the work matrix `tempMat`.
! This avoids a memory allocation inside the routine.
!
! The routine sets `ans(1:nrow, 1:ncol)` to zero first.
! Then it fills that block.
! It leaves the rest of `ans` unchanged.
! The routine overwrites `tempMat(1:test%nns, 1:trial%nns)`.
! It leaves the rest of `tempMat` unchanged.
!
! Changes:
!   - 2026-12-11: Accepts a `tempMat` larger than needed
!
! Examples
!
! - [test 3](|base|StiffnessMatrix/examples/StiffnessMatrix_test_3.F90)
! - [test 7](|base|StiffnessMatrix/examples/StiffnessMatrix_test_7.F90)
!
! See also: [[StiffnessMatrix]]

INTERFACE StiffnessMatrix_
  MODULE PURE SUBROUTINE obj_StiffnessMatrix6_(test, trial, lambda, mu, &
                                               tempMat, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test, trial
    !! shape function data of the test and trial functions
    REAL(DFP), INTENT(IN) :: lambda(:)
    !! first Lame parameter at the quadrature points,
    !! size `trial%nips`
    REAL(DFP), INTENT(IN) :: mu(:)
    !! shear modulus at the quadrature points, size `trial%nips`
    REAL(DFP), INTENT(INOUT) :: tempMat(:, :)
    !! work matrix, its size must be at least `test%nns` by `trial%nns`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! stiffness matrix, its size must be at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`,
    !! `test%nns * test%nsd` and `trial%nns * trial%nsd`
  END SUBROUTINE obj_StiffnessMatrix6_
END INTERFACE StiffnessMatrix_

!----------------------------------------------------------------------------
!                                                           StiffnessMatrix_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-02
! summary: Stiffness matrix with a Voigt tangent at each quadrature point
!
! This routine writes the element stiffness matrix into a preallocated
! matrix `ans`.
! The material tangent `Cijkl` is a raw array with one Voigt matrix at
! each quadrature point.
! An example is the consistent tangent of an elastoplastic model.
!
! `Cijkl(:, :, ips)` is the Voigt tangent at quadrature point `ips`.
! The Voigt order is `[11]` in 1D, `[11, 22, 12]` in 2D and
! `[11, 22, 33, 12, 23, 13]` in 3D.
! `Cijkl` maps the engineering strain vector to the stress vector.
! The engineering shear strain is $\gamma = 2\varepsilon$.
! `Cijkl` need not be symmetric.
!
! The routine sets `ans(1:nrow, 1:ncol)` to zero first.
! Then it fills that block.
! It leaves the rest of `ans` unchanged.
!
! The row of component `i` and node `I` is `(i - 1) * nns + I`.
! The columns use the same rule.
!
! @note
! In 2D the tangent must use the reduced order `[11, 22, 12]`.
! Reduce a 3D tangent first with [[ReduceVoigtTangent_]].
! Use `VoigtFormPlaneStrain` or `VoigtFormPlaneStress`.
! @endnote
!
! @note
! The axisymmetric form with 4 components is not supported.
! @endnote
!
! Formula:
!
! $$
! K_{iI,jJ} = \int_{\Omega} \frac{\partial N^I}{\partial x_k}
! C_{ikjl} \frac{\partial N^J}{\partial x_l} d\Omega
! $$
!
! Examples
!
! - [test 1](|base|StiffnessMatrix/examples/StiffnessMatrix_test_1.F90)
!
! See also: [[InternalForceVector_]], [[ReduceVoigtTangent_]]

INTERFACE StiffnessMatrix_
  MODULE PURE SUBROUTINE obj_StiffnessMatrix7_(test, trial, Cijkl, ans, &
                                               nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function, with `nns1` nodes
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function, with `nns2` nodes.
    !! It must have the same `nsd` and `nips` as `test`.
    REAL(DFP), INTENT(IN) :: Cijkl(:, :, :)
    !! Voigt tangent at the quadrature points, shape at least
    !! `nv` by `nv` by `nips`, with `nv = nsd * (nsd + 1) / 2`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! stiffness matrix, its size must be at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `ans`, `nns1 * nsd`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `ans`, `nns2 * nsd`
  END SUBROUTINE obj_StiffnessMatrix7_
END INTERFACE StiffnessMatrix_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE StiffnessMatrix_Method
