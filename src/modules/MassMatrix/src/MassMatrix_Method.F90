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

MODULE MassMatrix_Method
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableVector_
USE BaseType, ONLY: FEVariableMatrix_
USE GlobalData, ONLY: DFP, I4B, LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: MassMatrix
PUBLIC :: MassMatrix_
PUBLIC :: ViscousBoundaryMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Returns the mass matrix with unit density.
!
! Returns the mass matrix in the space domain.
! The mass density is one.
! The result has `nns * opt` rows and columns.
! Here `nns` is the number of nodes of the element.
!
! If `opt` is larger than 1, `opt` copies of the matrix go along
! the diagonal. This is useful for vector-valued fields.
! The default of `opt` is 1.
!
! Formula:
!   $$ M(I,J) = \int_{\Omega} N^{I} N^{J} d\Omega $$
!
! Examples
!
! - [test 1](|base|MassMatrix/examples/MassMatrix_test_1.F90)
!
! See also: [[MassMatrix_]]

INTERFACE MassMatrix
  MODULE PURE FUNCTION obj_MassMatrix1(test, trial, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! Number of diagonal copies of the matrix, default 1
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Mass matrix, size `nns * opt` by `nns * opt`
  END FUNCTION obj_MassMatrix1
END INTERFACE MassMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Mass matrix with unit density, without allocation
!
! Writes the mass matrix into `ans`. The mass density is one.
! The caller must size `ans` for `nns * opt` rows and columns.
! Here `nns` is the number of nodes of the element.
!
! If `opt` is larger than 1, `opt` copies of the matrix go along
! the diagonal.
! The default of `opt` is 1.
! On return, `nrow` and `ncol` hold the size of the result.
!
! Formula:
!   $$ M(I,J) = \int_{\Omega} N^{I} N^{J} d\Omega $$
!
! Examples
!
! - [test 1](|base|MassMatrix/examples/MassMatrix__test_1.F90)
!
! See also: [[MassMatrix:obj_MassMatrix1]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_1(test, trial, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix, at least `nns * opt` by `nns * opt`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! Number of diagonal copies of the matrix, default 1
  END SUBROUTINE obj_MassMatrix_1
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Returns the mass matrix with a scalar density.
!
! Returns the mass matrix in the space domain.
! The density `rho` is a scalar `FEVariable_`.
! The result has `nns * opt` rows and columns.
! Here `nns` is the number of nodes of the element.
!
! If `opt` is larger than 1, `opt` copies of the matrix go along
! the diagonal. This is useful for vector-valued fields.
! The default of `opt` is 1.
!
! Formula:
!   $$ M(I,J) = \int_{\Omega} N^{I} \rho N^{J} d\Omega $$
!
! Examples
!
! - [test 1](|base|MassMatrix/examples/MassMatrix_test_1.F90)
!
! See also: [[MassMatrix_]]

INTERFACE MassMatrix
  MODULE PURE FUNCTION obj_MassMatrix2(test, trial, rho, rhorank, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Scalar density
    TYPE(FEVariableScalar_), INTENT(IN) :: rhorank
    !! Rank tag: `rho` is a scalar variable
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! Number of diagonal copies of the matrix, default 1
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Mass matrix, size `nns * opt` by `nns * opt`
  END FUNCTION obj_MassMatrix2
END INTERFACE MassMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Mass matrix with a scalar density, without allocation
!
! Writes the mass matrix into `ans` for a scalar `FEVariable_` density.
! The caller must size `ans` for `nns * opt` rows and columns.
! Here `nns` is the number of nodes of the element.
!
! If `opt` is larger than 1, `opt` copies of the matrix go along
! the diagonal.
! The default of `opt` is 1.
! On return, `nrow` and `ncol` hold the size of the result.
!
! Formula:
!   $$ M(I,J) = \int_{\Omega} N^{I} \rho N^{J} d\Omega $$
!
! Examples
!
! - [test 1](|base|MassMatrix/examples/MassMatrix__test_1.F90)
!
! See also: [[MassMatrix:obj_MassMatrix2]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_2(test, trial, rho, rhorank, &
                                      ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Scalar density
    TYPE(FEVariableScalar_), INTENT(IN) :: rhorank
    !! Rank tag: `rho` is a scalar variable
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix, at least `nns * opt` by `nns * opt`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! Number of diagonal copies of the matrix, default 1
  END SUBROUTINE obj_MassMatrix_2
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Returns the mass matrix with a vector-valued density.
!
! Returns the mass matrix in the space domain.
! The density `rho` is a vector `FEVariable_`, with components `v_i`.
! The argument `opt` selects the layout of the blocks.
!
! - If `opt` is 1, the blocks form one block column.
! - If `opt` is 2, the blocks form one block row.
! - If `opt` is 3, the blocks go along the diagonal.
! - If `opt` is 4, the blocks form a full block matrix.
!
! Each block has `test%nns` rows and `trial%nns` columns.
! For any other `opt`, the result has zero size.
!
! Changes:
!   - 2026-12-11: Implemented the four layouts
!
! Formula:
!   $$ opt = 1: M_{i1}(I,J) = \int_{\Omega} N^{I} v_i N^{J} d\Omega $$
!   $$ opt = 2: M_{1i}(I,J) = \int_{\Omega} N^{I} v_i N^{J} d\Omega $$
!   $$ opt = 3: M_{ii}(I,J) = \int_{\Omega} N^{I} v_i N^{J} d\Omega $$
!   $$ opt = 4: M_{ij}(I,J) = \int_{\Omega} N^{I} v_i v_j N^{J} d\Omega $$
!
! Examples
!
! - [test 4](|base|MassMatrix/examples/MassMatrix_test_4.F90)
!
! See also: [[MassMatrix_]]

INTERFACE MassMatrix
  MODULE PURE FUNCTION obj_MassMatrix3(test, trial, rho, rhorank, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Vector-valued density
    TYPE(FEVariableVector_), INTENT(IN) :: rhorank
    !! Rank tag: `rho` is a vector variable
    INTEGER(I4B), INTENT(IN) :: opt
    !! Layout of the matrix, from 1 to 4
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Mass matrix
  END FUNCTION obj_MassMatrix3
END INTERFACE MassMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-27
! summary: Mass matrix with a vector-valued density, no allocation
!
! Writes the mass matrix into `ans` for a vector `FEVariable_` density.
! The argument `opt` selects the layout of the matrix.
! See [[MassMatrix:obj_MassMatrix3]] for the four layouts.
!
! The routine writes only `ans(1:nrow, 1:ncol)`.
! If `opt` is not from 1 to 4, it sets `nrow` and `ncol` to 0.
!
! Changes:
!   - 2026-12-11: Implemented the four layouts
!
! Examples
!
! - [test 5](|base|MassMatrix/examples/MassMatrix__test_5.F90)
!
! See also: [[MassMatrix:obj_MassMatrix3]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_3(test, trial, rho, rhorank, opt, &
                                      nrow, ncol, ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Vector-valued density
    TYPE(FEVariableVector_), INTENT(IN) :: rhorank
    !! Rank tag: `rho` is a vector variable
    INTEGER(I4B), INTENT(IN) :: opt
    !! Layout of the matrix, from 1 to 4
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix, at least `nrow` by `ncol`
  END SUBROUTINE obj_MassMatrix_3
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Returns the mass matrix with a matrix-valued density.
!
! Returns the mass matrix in the space domain.
! The density `rho` is a matrix `FEVariable_`, with `nr` rows and `nc`
! columns.
! The result has `nns * nr` rows and `nns * nc` columns.
! Here `nns` is the number of nodes of the element.
!
! Formula:
!   $$ M_{ij}(I,J) = \int_{\Omega} N^{I} \rho_{ij} N^{J} d\Omega $$
!
! Examples
!
! - [test 1](|base|MassMatrix/examples/MassMatrix_test_1.F90)
!   includes a matrix density
!
! See also: [[MassMatrix_]]

INTERFACE MassMatrix
  MODULE PURE FUNCTION obj_MassMatrix4(test, trial, rho, rhorank) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Matrix-valued density
    TYPE(FEVariableMatrix_), INTENT(IN) :: rhorank
    !! Rank tag: `rho` is a matrix variable
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Mass matrix, size `nns * nr` by `nns * nc`
  END FUNCTION obj_MassMatrix4
END INTERFACE MassMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date:   2025-03-02
! summary: Mass matrix with a matrix-valued density, without allocation
!
! Writes the mass matrix into `ans` for a matrix `FEVariable_` density.
! The density `rho` has `nr` rows and `nc` columns.
! The routine first fills the work array `m4`.
! It then converts `m4` into the matrix `ans`.
! The caller must supply `m4` with the right size.
!
! Formula:
!   $$ M_{ij}(I,J) = \int_{\Omega} N^{I} \rho_{ij} N^{J} d\Omega $$
!
! Examples
!
! - [test 1](|base|MassMatrix/examples/MassMatrix__test_1.F90)
!   includes a matrix density
!
! See also: [[MassMatrix]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_4( &
    test, trial, rho, rhorank, m4, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Matrix-valued density
    TYPE(FEVariableMatrix_), INTENT(IN) :: rhorank
    !! Rank tag: `rho` is a matrix variable
    REAL(DFP), INTENT(INOUT) :: m4(:, :, :, :)
    !! Work array, size at least `nns`, `nns`, `nr`, `nc`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
  END SUBROUTINE obj_MassMatrix_4
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-15
! summary: Returns the mass matrix of a viscous (absorbing) boundary.
!
! Returns the mass matrix used on a viscous boundary.
! The Lame parameters `lambda` and `mu` and the density `rho` are
! scalar `FEVariable_` values.
! The matrix has `nsd * test%nns` rows and `nsd * trial%nns` columns.
! Here `nsd` is the number of space dimensions and `nns` is the number
! of shape functions.
!
! The function uses the normal vector of the shape data.
! It gives the same result as `ViscousBoundaryMassMatrix`.
!
! Changes:
!   - 2026-12-11: `test` and `trial` can have different `nns`
!
! Formula:
!   $$ b = \sqrt{\rho \mu}, \quad
!      a = \sqrt{\rho (\lambda + 2 \mu)} - b $$
!   $$ M_{ij}(I,J) = \int_{\Gamma} N^{I} N^{J}
!      (a n_i n_j + b \delta_{ij}) d\Gamma $$
!
! Examples
!
! - [test 2](|base|MassMatrix/examples/MassMatrix_test_2.F90)
! - [test 3](|base|MassMatrix/examples/MassMatrix_test_3.F90)
!   with different test and trial functions
!
! See also: [[MassMatrix_]]

INTERFACE MassMatrix
  MODULE PURE FUNCTION obj_MassMatrix5(test, trial, lambda, mu, rho, &
                                    lambdaRank, muRank, rhoRank) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: lambda
    !! First Lame parameter
    CLASS(FEVariable_), INTENT(IN) :: mu
    !! Second Lame parameter
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Mass density
    TYPE(FEVariableScalar_), INTENT(IN) :: lambdaRank, muRank, rhoRank
    !! Rank tags: `lambda`, `mu` and `rho` are scalar variables
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Mass matrix, size `nsd * test%nns` by `nsd * trial%nns`
  END FUNCTION obj_MassMatrix5
END INTERFACE MassMatrix

INTERFACE ViscousBoundaryMassMatrix
  MODULE PROCEDURE obj_MassMatrix5
END INTERFACE ViscousBoundaryMassMatrix

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-15
! summary: Mass matrix of a viscous boundary, without allocation
!
! Writes the mass matrix of a viscous boundary into `ans`.
! See [[MassMatrix:obj_MassMatrix5]] for the formula.
!
! The routine writes only `ans(1:nrow, 1:ncol)`.
! On return, `nrow` is `nsd * test%nns` and `ncol` is `nsd * trial%nns`.
! Here `nsd` is the number of space dimensions.
!
! Changes:
!   - 2026-12-11: Implemented the routine
!
! Examples
!
! - [test 6](|base|MassMatrix/examples/MassMatrix__test_6.F90)
!
! See also: [[MassMatrix:obj_MassMatrix5]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_5( &
    test, trial, lambda, mu, rho, lambdaRank, muRank, rhoRank, ans, &
    nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! Shape data for the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! Shape data for the trial function
    CLASS(FEVariable_), INTENT(IN) :: lambda
    !! First Lame parameter
    CLASS(FEVariable_), INTENT(IN) :: mu
    !! Second Lame parameter
    CLASS(FEVariable_), INTENT(IN) :: rho
    !! Mass density
    TYPE(FEVariableScalar_), INTENT(IN) :: lambdaRank, muRank, rhoRank
    !! Rank tags: `lambda`, `mu` and `rho` are scalar variables
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix, at least `nsd * test%nns` by `nsd * trial%nns`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
  END SUBROUTINE obj_MassMatrix_5
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-15
! summary: Mass matrix from shape function arrays, no allocation
!
! Writes the mass matrix into `ans` from arrays of shape function values.
! It first sets the block `ans(1:nns1, 1:nns2)` to zero.
! It then adds the integral over the integration points.
! The routine does not touch the rest of `ans`.
!
! On return, `nrow` is `nns1` and `ncol` is `nns2`.
!
! Formula:
!   $$ M(I,J) = \sum_{k=1}^{nips} N(I,k) M(J,k) js_k ws_k thickness_k $$
!
! Examples
!
! - [test 2](|base|MassMatrix/examples/MassMatrix__test_2.F90)
!
! See also: [[MassMatrix:obj_MassMatrix_7]], [[MassMatrix:obj_MassMatrix_10]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_6( &
    N, M, js, ws, thickness, nips, nns1, nns2, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! Test function values, `N(I, k)` at integration point `k`
    REAL(DFP), INTENT(IN) :: M(:, :)
    !! Trial function values, `M(J, k)` at integration point `k`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian determinant at the integration points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! Weights at the integration points
    REAL(DFP), INTENT(IN) :: thickness(:)
    !! Thickness at the integration points
    INTEGER(I4B), INTENT(IN) :: nips, nns1, nns2
    !! Number of integration points
    !! Number of shape functions of the test function
    !! Number of shape functions of the trial function
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix, at least `nns1` by `nns2`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
  END SUBROUTINE obj_MassMatrix_6
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-15
! summary: Mass matrix from shape function arrays, can skip vertices
!
! Writes the mass matrix into `ans` from arrays of shape function values.
! It works like [[MassMatrix:obj_MassMatrix_6]].
!
! If `skipVertices` is false, it computes the full matrix.
! The result has `nns1` rows and `nns2` columns.
!
! If `skipVertices` is true, it drops the first `tVertices` shape
! functions of the test and trial functions.
! The result has `nns1 - tVertices` rows and `nns2 - tVertices` columns.
! If `nns1` or `nns2` is not larger than `tVertices`, it sets `nrow` and
! `ncol` to 0 and leaves `ans` unchanged.
!
! Examples
!
! - [test 2](|base|MassMatrix/examples/MassMatrix__test_2.F90)
!
! See also: [[MassMatrix:obj_MassMatrix_6]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_7( &
    N, M, js, ws, thickness, nips, nns1, nns2, skipVertices, tVertices, &
    ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! Test function values, `N(I, k)` at integration point `k`
    REAL(DFP), INTENT(IN) :: M(:, :)
    !! Trial function values, `M(J, k)` at integration point `k`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian determinant at the integration points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! Weights at the integration points
    REAL(DFP), INTENT(IN) :: thickness(:)
    !! Thickness at the integration points
    INTEGER(I4B), INTENT(IN) :: nips, nns1, nns2
    !! Number of integration points
    !! Number of shape functions of the test function
    !! Number of shape functions of the trial function
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! If true, skips the first `tVertices` rows and columns
    INTEGER(I4B), INTENT(IN) :: tVertices
    !! Number of vertex shape functions to skip.
    !! Used only if `skipVertices` is true
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
  END SUBROUTINE obj_MassMatrix_7
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-15
! summary: Space-time mass matrix from shape function arrays
!
! Writes the space-time mass matrix into `ans`, without allocation.
! The caller gives the shape function values in space and in time.
! The result has `nnt1 * nns1` rows and `nnt2 * nns2` columns.
!
! The routine first sets this block of `ans` to zero.
! It then adds the product of the time and space integrals.
! The routine does not touch the rest of `ans`.
!
! On return, `nrow` is `nnt1 * nns1` and `ncol` is `nnt2 * nns2`.
!
! Formula:
!   $$ w_{kl} = js_k ws_k \, spaceThickness_k \,
!      jt_l wt_l \, timeThickness_l $$
!   $$ M = \sum_{l=1}^{nipt} \sum_{k=1}^{nips} w_{kl}
!      (t^{N}_l t^{M \, T}_l) \otimes (s^{N}_k s^{M \, T}_k) $$
!
! Here `s^N_k` and `s^M_k` are the columns of `spaceN` and `spaceM`.
! The vectors `t^N_l` and `t^M_l` are the columns of `timeN` and `timeM`.
!
! Examples
!
! - [test 3](|base|MassMatrix/examples/MassMatrix__test_3.F90)
!
! See also: [[MassMatrix:obj_MassMatrix_9]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_8( &
    spaceN, spaceM, timeN, timeM, js, ws, jt, wt, spaceThickness, &
    timeThickness, nips, nns1, nns2, nipt, nnt1, nnt2, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: spaceN(:, :), spaceM(:, :)
    !! Test and trial function values in space, indexed by shape
    !! function and space integration point
    REAL(DFP), INTENT(IN) :: timeN(:, :), timeM(:, :)
    !! Test and trial function values in time, indexed by shape
    !! function and time integration point
    REAL(DFP), INTENT(IN) :: js(:), jt(:)
    !! Jacobian determinant at the space and time integration points
    REAL(DFP), INTENT(IN) :: ws(:), wt(:)
    !! Weights at the space and time integration points
    REAL(DFP), INTENT(IN) :: spaceThickness(:), timeThickness(:)
    !! Thickness at the space and time integration points
    INTEGER(I4B), INTENT(IN) :: nips, nns1, nns2, nipt, nnt1, nnt2
    !! Number of integration points in space.
    !! Number of space shape functions of the test function.
    !! Number of space shape functions of the trial function.
    !! Number of integration points in time.
    !! Number of time shape functions of the test function.
    !! Number of time shape functions of the trial function.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix, at least `nnt1 * nns1` by `nnt2 * nns2`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
  END SUBROUTINE obj_MassMatrix_8
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-15
! summary: Space-time mass matrix, can skip vertices
!
! Writes the space-time mass matrix into `ans`, without allocation.
! It works like [[MassMatrix:obj_MassMatrix_8]].
!
! If `skipVertices` is false, it computes the full matrix.
!
! If `skipVertices` is true, it drops the first `tSpaceVertices` shape
! functions in space and the first `tTimeVertices` shape functions in
! time. This applies to both the test and the trial functions.
! If any of `nns1`, `nns2`, `nnt1` or `nnt2` is not larger than its
! skip count, it sets `nrow` and `ncol` to 0 and leaves `ans` unchanged.
!
! Examples
!
! - [test 3](|base|MassMatrix/examples/MassMatrix__test_3.F90)
!
! See also: [[MassMatrix:obj_MassMatrix_8]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_9( &
    spaceN, spaceM, timeN, timeM, js, ws, jt, wt, spaceThickness, &
    timeThickness, nips, nns1, nns2, nipt, nnt1, nnt2, &
    skipVertices, tSpaceVertices, tTimeVertices, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: spaceN(:, :), spaceM(:, :)
    !! Test and trial function values in space, indexed by shape
    !! function and space integration point
    REAL(DFP), INTENT(IN) :: timeN(:, :), timeM(:, :)
    !! Test and trial function values in time, indexed by shape
    !! function and time integration point
    REAL(DFP), INTENT(IN) :: js(:), jt(:)
    !! Jacobian determinant at the space and time integration points
    REAL(DFP), INTENT(IN) :: ws(:), wt(:)
    !! Weights at the space and time integration points
    REAL(DFP), INTENT(IN) :: spaceThickness(:), timeThickness(:)
    !! Thickness at the space and time integration points
    INTEGER(I4B), INTENT(IN) :: nips, nns1, nns2, nipt, nnt1, nnt2
    !! Number of integration points in space.
    !! Number of space shape functions of the test function.
    !! Number of space shape functions of the trial function.
    !! Number of integration points in time.
    !! Number of time shape functions of the test function.
    !! Number of time shape functions of the trial function.
    LOGICAL(LGT), INTENT(IN) :: skipVertices
    !! If true, skips the first vertex shape functions
    INTEGER(I4B), INTENT(IN) :: tSpaceVertices, tTimeVertices
    !! Number of vertex shape functions to skip in space and in time.
    !! Used only if `skipVertices` is true
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
  END SUBROUTINE obj_MassMatrix_9
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!                                              MassMatrix@MassMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-01-15
! summary: Mass matrix from shape function arrays, updates `ans`
!
! Updates the mass matrix in `ans` from arrays of shape function values.
! The new value is `ansCoeff * ans + scale * M`.
! Here `M` is the mass matrix of [[MassMatrix:obj_MassMatrix_6]].
!
! Unlike `obj_MassMatrix_6`, this routine does not zero `ans` first.
! The block `ans(1:nns1, 1:nns2)` must hold valid values on entry.
!
! On return, `nrow` is `nns1` and `ncol` is `nns2`.
!
! Changes:
!   - 2026-12-11: `ansCoeff` scales the old `ans` only once
!
! Examples
!
! - [test 2](|base|MassMatrix/examples/MassMatrix__test_2.F90)
! - [test 4](|base|MassMatrix/examples/MassMatrix__test_4.F90)
!   with `ansCoeff` 0.5 and 0
!
! See also: [[MassMatrix:obj_MassMatrix_6]]

INTERFACE MassMatrix_
  MODULE PURE SUBROUTINE obj_MassMatrix_10( &
    N, M, js, ws, thickness, nips, nns1, nns2, ans, nrow, ncol, &
    ansCoeff, scale)
    REAL(DFP), INTENT(IN) :: N(:, :)
    !! Test function values, `N(I, k)` at integration point `k`
    REAL(DFP), INTENT(IN) :: M(:, :)
    !! Trial function values, `M(J, k)` at integration point `k`
    REAL(DFP), INTENT(IN) :: js(:)
    !! Jacobian determinant at the integration points
    REAL(DFP), INTENT(IN) :: ws(:)
    !! Weights at the integration points
    REAL(DFP), INTENT(IN) :: thickness(:)
    !! Thickness at the integration points
    INTEGER(I4B), INTENT(IN) :: nips, nns1, nns2
    !! Number of integration points
    !! Number of shape functions of the test function
    !! Number of shape functions of the trial function
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Mass matrix, at least `nns1` by `nns2`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`
    REAL(DFP), INTENT(IN) :: ansCoeff, scale
    !! `ansCoeff` multiplies the old values of `ans`.
    !! `scale` multiplies the new contribution
  END SUBROUTINE obj_MassMatrix_10
END INTERFACE MassMatrix_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MassMatrix_Method
