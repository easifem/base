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

MODULE DiffusionMatrix_Method
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: FEVariableScalar_
USE BaseType, ONLY: FEVariableVector_
USE BaseType, ONLY: FEVariableMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE

PUBLIC :: DiffusionMatrix
PUBLIC :: DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with unit
!   coefficient
!
! Returns the diffusion matrix of an element.
! The diffusion coefficient is one.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{i}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{k}}
!   \frac{\partial N^{J}}{\partial x_{k}}d\Omega
!   $$
!
! Examples
!
! - [test 1](|base|DiffusionMatrix/examples/DiffusionMatrix_test_1.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_1(test, trial, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_1
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-07-28
! summary: Computes the diffusion matrix of an element with unit
!   coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The diffusion coefficient is one.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{i}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{k}}
!   \frac{\partial N^{J}}{\partial x_{k}}d\Omega
!   $$
!
! Examples
!
! - [test 1](|base|DiffusionMatrix/examples/DiffusionMatrix_test_1.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix1_(test, trial, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix1_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                     DiffusionMatrix@DiffusionMatrixMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a scalar
!   coefficient
!
! Returns the diffusion matrix of an element.
! The diffusion coefficient `k` is a scalar `FEVariable_`.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int k\frac{\partial N^{I}}{\partial x_{i}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int k
!   \frac{\partial N^{I}}{\partial x_{p}}
!   \frac{\partial N^{J}}{\partial x_{p}}d\Omega
!   $$
!
! Examples
!
! - [test 2](|base|DiffusionMatrix/examples/DiffusionMatrix_test_2.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_2(test, trial, k, krank, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! scalar diffusion coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the scalar interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_2
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a scalar
!   coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The diffusion coefficient `k` is a scalar `FEVariable_`.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int k\frac{\partial N^{I}}{\partial x_{i}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int k
!   \frac{\partial N^{I}}{\partial x_{p}}
!   \frac{\partial N^{J}}{\partial x_{p}}d\Omega
!   $$
!
! Examples
!
! - [test 2](|base|DiffusionMatrix/examples/DiffusionMatrix_test_2.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix2_(test, trial, k, krank, opt, &
                                           ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! scalar diffusion coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the scalar interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE DiffusionMatrix2_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a vector
!   coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `k` is a vector `v`.
! The function projects both gradients on `v` before it integrates.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_3(test, trial, k, krank, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! vector coefficient `v`
    TYPE(FEVariableVector_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the vector interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_3
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a vector
!   coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `k` is a vector `v`.
! The routine projects both gradients on `v` before it integrates.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix3_( &
    test, trial, k, krank, c1bar, c2bar, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! vector coefficient `v`
    TYPE(FEVariableVector_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the vector interpolation
    REAL(DFP), INTENT(INOUT) :: c1bar(:)
    !! work array for the projection of `test%dNdXt` on `v`;
    !! its size is at least `test%nns`
    REAL(DFP), INTENT(INOUT) :: c2bar(:)
    !! work array for the projection of `trial%dNdXt` on `v`;
    !! its size is at least `trial%nns`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix3_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a matrix
!   coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `k` is a matrix, for example an anisotropic tensor.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_4(test, trial, k, krank, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! matrix coefficient `k_{pq}`
    TYPE(FEVariableMatrix_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the matrix interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_4
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a matrix
!   coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `k` is a matrix, for example an anisotropic tensor.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix4_(test, trial, k, krank, opt, &
                                           ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! matrix coefficient `k_{pq}`
    TYPE(FEVariableMatrix_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the matrix interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE DiffusionMatrix4_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with two scalar
!   coefficients
!
! Returns the diffusion matrix of an element.
! The diffusion coefficient is the product of the scalars `c1` and `c2`.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int c_{1}c_{2}\frac{\partial N^{I}}{\partial x_{p}}
!   \frac{\partial N^{J}}{\partial x_{p}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int c_{1}c_{2}
!   \frac{\partial N^{I}}{\partial x_{p}}
!   \frac{\partial N^{J}}{\partial x_{p}}d\Omega
!   $$
!
! Examples
!
! - [test 2](|base|DiffusionMatrix/examples/DiffusionMatrix_test_2.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_5(test, trial, c1, c2, c1rank, &
                                         c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first scalar coefficient
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second scalar coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_5
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with two scalar
!   coefficients, without allocation
!
! Computes the diffusion matrix of an element.
! The diffusion coefficient is the product of the scalars `c1` and `c2`.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int c_{1}c_{2}\frac{\partial N^{I}}{\partial x_{p}}
!   \frac{\partial N^{J}}{\partial x_{p}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int c_{1}c_{2}
!   \frac{\partial N^{I}}{\partial x_{p}}
!   \frac{\partial N^{J}}{\partial x_{p}}d\Omega
!   $$
!
! Examples
!
! - [test 2](|base|DiffusionMatrix/examples/DiffusionMatrix_test_2.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix5_(test, trial, c1, c2, c1rank, &
                                           c2rank, opt, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! first scalar coefficient
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! second scalar coefficient
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE DiffusionMatrix5_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a scalar
!   and a vector coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a scalar `rho`.
! The coefficient `c2` is a vector `v`.
! The function projects both gradients on `v` before it integrates.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int\rho
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_6(test, trial, c1, c2, c1rank, &
                                         c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! scalar coefficient `rho`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! vector coefficient `v`
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the scalar interpolation
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the vector interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_6
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a scalar
!   and a vector coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a scalar `rho`.
! The coefficient `c2` is a vector `v`.
! The routine projects both gradients on `v` before it integrates.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int\rho
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix6_( &
    test, trial, c1, c2, c1rank, c2rank, c1bar, c2bar, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! scalar coefficient `rho`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! vector coefficient `v`
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the scalar interpolation
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the vector interpolation
    REAL(DFP), INTENT(INOUT) :: c1bar(:)
    !! work array for the projection of `test%dNdXt` on `v`;
    !! its size is at least `test%nns`
    REAL(DFP), INTENT(INOUT) :: c2bar(:)
    !! work array for the projection of `trial%dNdXt` on `v`;
    !! its size is at least `trial%nns`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix6_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a scalar
!   and a matrix coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a scalar `rho`.
! The coefficient `c2` is a matrix `k`, for example an anisotropic tensor.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int\rho
!   \frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
! - [test 5](|base|DiffusionMatrix/examples/DiffusionMatrix_test_5.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_7(test, trial, c1, c2, c1rank, &
                                         c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! scalar coefficient `rho`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! matrix coefficient `k`
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the scalar interpolation
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the matrix interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_7
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a scalar
!   and a matrix coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a scalar `rho`.
! The coefficient `c2` is a matrix `k`, for example an anisotropic tensor.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int\rho
!   \frac{\partial N^{I}}{\partial x_{p}}k_{pq}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
! - [test 5](|base|DiffusionMatrix/examples/DiffusionMatrix_test_5.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix7_(test, trial, c1, c2, c1rank, &
                                           c2rank, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! scalar coefficient `rho`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! matrix coefficient `k`
    TYPE(FEVariableScalar_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the scalar interpolation
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the matrix interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE DiffusionMatrix7_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a vector
!   and a scalar coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a vector `v`.
! The coefficient `c2` is a scalar `rho`.
! The function projects both gradients on `v` before it integrates.
! The function allocates the result.
!
! It gives the same matrix as the scalar and vector procedure with `c1`
! and `c2` swapped.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! @note
! The function ignores the values of `c1rank` and `c2rank`. It treats
! `c1` as a vector and `c2` as a scalar.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int\rho
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_8(test, trial, c1, c2, c1rank, &
                                         c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! vector coefficient `v`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! scalar coefficient `rho`
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects this procedure
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects this procedure
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_8
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a vector
!   and a scalar coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a vector `v`.
! The coefficient `c2` is a scalar `rho`.
! The routine projects both gradients on `v` before it integrates.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! It gives the same matrix as the scalar and vector procedure with `c1`
! and `c2` swapped.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! @note
! The routine ignores the values of `c1rank` and `c2rank`. It treats
! `c1` as a vector and `c2` as a scalar.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int\rho
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}v_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix8_( &
    test, trial, c1, c2, c1rank, c2rank, c1bar, c2bar, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! vector coefficient `v`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! scalar coefficient `rho`
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects this procedure
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects this procedure
    REAL(DFP), INTENT(INOUT) :: c1bar(:)
    !! work array for the projection of `test%dNdXt` on `v`;
    !! its size is at least `test%nns`
    REAL(DFP), INTENT(INOUT) :: c2bar(:)
    !! work array for the projection of `trial%dNdXt` on `v`;
    !! its size is at least `trial%nns`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix8_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with two vector
!   coefficients
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a vector `v`.
! The coefficient `c2` is a vector `w`.
! The function projects the test gradient on `v`.
! It projects the trial gradient on `w`.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{p}}v_{p}w_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}w_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_9( &
    test, trial, c1, c2, c1rank, c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! vector coefficient `v`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! vector coefficient `w`
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the vector interpolation
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the vector interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_9
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with two vector
!   coefficients, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a vector `v`.
! The coefficient `c2` is a vector `w`.
! The routine projects the test gradient on `v`.
! It projects the trial gradient on `w`.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{p}}v_{p}w_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{p}}v_{p}w_{q}
!   \frac{\partial N^{J}}{\partial x_{q}}d\Omega
!   $$
!
! Examples
!
! - [test 3](|base|DiffusionMatrix/examples/DiffusionMatrix_test_3.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix9_( &
    test, trial, c1, c2, c1rank, c2rank, c1bar, c2bar, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! vector coefficient `v`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! vector coefficient `w`
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the vector interpolation
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the vector interpolation
    REAL(DFP), INTENT(INOUT) :: c1bar(:)
    !! work array for the projection of `test%dNdXt` on `v`;
    !! its size is at least `test%nns`
    REAL(DFP), INTENT(INOUT) :: c2bar(:)
    !! work array for the projection of `trial%dNdXt` on `w`;
    !! its size is at least `trial%nns`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix9_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a vector
!   and a matrix coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a vector `v`.
! The coefficient `c2` is a matrix `b`.
! The function first forms the vector `c` from `v` and `b`.
! It projects both gradients on `c` before it integrates.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   c_{q}=v_{p}b_{pq}
!   $$
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{q}}c_{q}c_{r}
!   \frac{\partial N^{J}}{\partial x_{r}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{q}}c_{q}c_{r}
!   \frac{\partial N^{J}}{\partial x_{r}}d\Omega
!   $$
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_10(test, trial, c1, c2, c1rank, &
                                          c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! vector coefficient `v`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! matrix coefficient `b`
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the vector interpolation
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the matrix interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_10
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a vector
!   and a matrix coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a vector `v`.
! The coefficient `c2` is a matrix `b`.
! The routine first forms the vector `c` from `v` and `b`.
! It projects both gradients on `c` before it integrates.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   c_{q}=v_{p}b_{pq}
!   $$
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{q}}c_{q}c_{r}
!   \frac{\partial N^{J}}{\partial x_{r}}d\Omega
!   $$
!
!   With `opt`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\delta_{ij}\int
!   \frac{\partial N^{I}}{\partial x_{q}}c_{q}c_{r}
!   \frac{\partial N^{J}}{\partial x_{r}}d\Omega
!   $$
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix10_( &
    test, trial, c1, c2, c1rank, c2rank, c1bar, c2bar, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! vector coefficient `v`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! matrix coefficient `b`
    TYPE(FEVariableVector_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the vector interpolation
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the matrix interpolation
    REAL(DFP), INTENT(INOUT) :: c1bar(:)
    !! work array for the projection of `test%dNdXt` on `c`;
    !! its size is at least `test%nns`
    REAL(DFP), INTENT(INOUT) :: c2bar(:)
    !! work array for the projection of `trial%dNdXt` on `c`;
    !! its size is at least `trial%nns`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix10_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a matrix
!   and a scalar coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a matrix `k`.
! The coefficient `c2` is a scalar `rho`.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{i}}k_{ij}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt`, the function repeats this matrix `opt` times on the
!   diagonal.
!
! Examples
!
! - [test 5](|base|DiffusionMatrix/examples/DiffusionMatrix_test_5.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_11(test, trial, c1, c2, c1rank, &
                                          c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! matrix coefficient `k`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! scalar coefficient `rho`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the matrix interpolation
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the scalar interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_11
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a matrix
!   and a scalar coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a matrix `k`.
! The coefficient `c2` is a scalar `rho`.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\rho\frac{\partial N^{I}}{\partial x_{i}}k_{ij}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt`, the routine repeats this matrix `opt` times on the
!   diagonal.
!
! Examples
!
! - [test 5](|base|DiffusionMatrix/examples/DiffusionMatrix_test_5.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix11_( &
    test, trial, c1, c2, c1rank, c2rank, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! matrix coefficient `k`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! scalar coefficient `rho`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the matrix interpolation
    TYPE(FEVariableScalar_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the scalar interpolation
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix11_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with a matrix
!   and a vector coefficient
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a matrix `b`.
! The coefficient `c2` is a vector `v`.
! The function first forms the vector `c` from `b` and `v`.
! It projects both gradients on `c` before it integrates.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   c_{i}=b_{ip}v_{p}
!   $$
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{i}}c_{i}c_{j}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt`, the function repeats this matrix `opt` times on the
!   diagonal.
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_12(test, trial, c1, c2, c1rank, &
                                          c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! matrix coefficient `b`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! vector coefficient `v`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the matrix interpolation
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the vector interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_12
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with a matrix
!   and a vector coefficient, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a matrix `b`.
! The coefficient `c2` is a vector `v`.
! The routine first forms the vector `c` from `b` and `v`.
! It projects both gradients on `c` before it integrates.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   c_{i}=b_{ip}v_{p}
!   $$
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{i}}c_{i}c_{j}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt`, the routine repeats this matrix `opt` times on the
!   diagonal.
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix12_( &
    test, trial, c1, c2, c1rank, c2rank, c1bar, c2bar, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! matrix coefficient `b`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! vector coefficient `v`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the matrix interpolation
    TYPE(FEVariableVector_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the vector interpolation
    REAL(DFP), INTENT(INOUT) :: c1bar(:)
    !! work array for the projection of `test%dNdXt` on `c`;
    !! its size is at least `test%nns`
    REAL(DFP), INTENT(INOUT) :: c2bar(:)
    !! work array for the projection of `trial%dNdXt` on `c`;
    !! its size is at least `trial%nns`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix12_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element with two matrix
!   coefficients
!
! Returns the diffusion matrix of an element.
! The coefficient `c1` is a matrix `b`.
! The coefficient `c2` is a matrix `c`.
! The function uses the product `b c` as the diffusion tensor.
! The function allocates the result.
!
! If `opt` is present, the function puts `opt` copies of the matrix on
! the diagonal. The result then has `opt * test%nns` rows and
! `opt * trial%nns` columns.
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{i}}b_{ip}c_{pj}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt`, the function repeats this matrix `opt` times on the
!   diagonal.
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_13(test, trial, c1, c2, c1rank, &
                                          c2rank, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! matrix coefficient `b`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! matrix coefficient `c`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the matrix interpolation
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the matrix interpolation
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_13
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element with two matrix
!   coefficients, without allocation
!
! Computes the diffusion matrix of an element.
! The coefficient `c1` is a matrix `b`.
! The coefficient `c2` is a matrix `c`.
! The routine uses the product `b c` as the diffusion tensor.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
! It does not touch the rest of `ans`.
!
! If `opt` is present, the routine puts `opt` copies of the matrix on
! the diagonal. Then `nrow = opt * test%nns`.
! Also `ncol = opt * trial%nns`.
!
! @note
! `ans` must be at least `nrow` by `ncol`.
! @endnote
!
! Formula:
!   Without `opt`:
!
!   $$
!   M(I,J)=\int\frac{\partial N^{I}}{\partial x_{i}}b_{ip}c_{pj}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt`, the routine repeats this matrix `opt` times on the
!   diagonal.
!
! Examples
!
! - [test 4](|base|DiffusionMatrix/examples/DiffusionMatrix_test_4.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix13_( &
    test, trial, c1, c2, c1rank, c2rank, ans, nrow, ncol, opt)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: c1
    !! matrix coefficient `b`
    CLASS(FEVariable_), INTENT(IN) :: c2
    !! matrix coefficient `c`
    TYPE(FEVariableMatrix_), INTENT(IN) :: c1rank
    !! rank tag of `c1`; it selects the matrix interpolation
    TYPE(FEVariableMatrix_), INTENT(IN) :: c2rank
    !! rank tag of `c2`; it selects the matrix interpolation
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! number of diagonal copies; the default is no copies
  END SUBROUTINE DiffusionMatrix13_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Returns the diffusion matrix of an element in block form
!
! Returns the diffusion matrix of an element in block form.
! The function allocates the result.
! It has `test%nns * test%nsd` rows and `trial%nns * test%nsd` columns.
!
! The value of `opt(1)` selects the block layout.
! If `opt(1)` is 2, the function swaps the two derivative indices.
! Any other value gives the layout of `opt(1) = 1`.
!
! Formula:
!   With `opt(1) = 1`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int\frac{\partial N^{I}}{\partial x_{i}}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt(1) = 2`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int\frac{\partial N^{I}}{\partial x_{j}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
! Examples
!
! - [test 6](|base|DiffusionMatrix/examples/DiffusionMatrix_test_6.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_14(test, trial, opt) RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    INTEGER(I4B), INTENT(IN) :: opt(1)
    !! block layout, 1 or 2
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_14
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-01
! summary: Computes the diffusion matrix of an element in block form,
!   without allocation
!
! Computes the diffusion matrix of an element in block form.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
!
! The value of `opt(1)` selects the block layout.
! If `opt(1)` is 2, the routine swaps the two derivative indices.
! Any other value gives the layout of `opt(1) = 1`.
!
! @note
! `ans` must be at least `test%nns * test%nsd` by
! `trial%nns * test%nsd`.
! @endnote
!
! Formula:
!   With `opt(1) = 1`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int\frac{\partial N^{I}}{\partial x_{i}}
!   \frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt(1) = 2`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int\frac{\partial N^{I}}{\partial x_{j}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
! Examples
!
! - [test 6](|base|DiffusionMatrix/examples/DiffusionMatrix_test_6.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix14_( &
    test, trial, mat4, opt, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    REAL(DFP), INTENT(INOUT) :: mat4(:, :, :, :)
    !! work array; its sizes are at least
    !! `test%nns`, `trial%nns`, `test%nsd`, `test%nsd`
    INTEGER(I4B), INTENT(IN) :: opt(1)
    !! block layout, 1 or 2
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE DiffusionMatrix14_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!                                                            DiffusionMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Returns the diffusion matrix of an element with a scalar
!   coefficient, in block form
!
! Returns the diffusion matrix of an element in block form.
! The coefficient `k` is a scalar.
! The function allocates the result.
! It has `test%nns * test%nsd` rows and `trial%nns * test%nsd` columns.
!
! The value of `opt(1)` selects the block layout.
! If `opt(1)` is 2, the function swaps the two derivative indices.
! Any other value gives the layout of `opt(1) = 1`.
!
! Formula:
!   With `opt(1) = 1`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int k\frac{\partial N^{I}}
!   {\partial x_{i}}\frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt(1) = 2`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int k\frac{\partial N^{I}}{\partial x_{j}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
! Examples
!
! - [test 6](|base|DiffusionMatrix/examples/DiffusionMatrix_test_6.F90)
!
! See also: [[DiffusionMatrix_]]

INTERFACE DiffusionMatrix
  MODULE PURE FUNCTION DiffusionMatrix_15(test, trial, k, krank, opt) &
    RESULT(ans)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! scalar coefficient `k`
    TYPE(FEVariableScalar_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the scalar interpolation
    INTEGER(I4B), INTENT(IN) :: opt(1)
    !! block layout, 1 or 2
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! diffusion matrix, allocated by the function
  END FUNCTION DiffusionMatrix_15
END INTERFACE DiffusionMatrix

!----------------------------------------------------------------------------
!                                                           DiffusionMatrix_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-02
! summary: Computes the diffusion matrix of an element with a scalar
!   coefficient, in block form, without allocation
!
! Computes the diffusion matrix of an element in block form.
! The coefficient `k` is a scalar.
! The result goes into `ans`, which the caller allocates.
! The routine writes the first `nrow` rows and `ncol` columns of `ans`.
!
! The value of `opt(1)` selects the block layout.
! If `opt(1)` is 2, the routine swaps the two derivative indices.
! Any other value gives the layout of `opt(1) = 1`.
!
! @note
! `ans` must be at least `test%nns * test%nsd` by
! `trial%nns * test%nsd`.
! @endnote
!
! Formula:
!   With `opt(1) = 1`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int k\frac{\partial N^{I}}
!   {\partial x_{i}}\frac{\partial N^{J}}{\partial x_{j}}d\Omega
!   $$
!
!   With `opt(1) = 2`:
!
!   $$
!   \left[M\right]_{IJ}^{ij}=\int k\frac{\partial N^{I}}{\partial x_{j}}
!   \frac{\partial N^{J}}{\partial x_{i}}d\Omega
!   $$
!
! Examples
!
! - [test 6](|base|DiffusionMatrix/examples/DiffusionMatrix_test_6.F90)
!
! See also: [[DiffusionMatrix]]

INTERFACE DiffusionMatrix_
  MODULE PURE SUBROUTINE DiffusionMatrix15_( &
    test, trial, k, krank, mat4, opt, ans, nrow, ncol)
    CLASS(ElemshapeData_), INTENT(IN) :: test
    !! shape function data of the test function
    CLASS(ElemshapeData_), INTENT(IN) :: trial
    !! shape function data of the trial function
    CLASS(FEVariable_), INTENT(IN) :: k
    !! scalar coefficient `k`
    TYPE(FEVariableScalar_), INTENT(IN) :: krank
    !! rank tag of `k`; it selects the scalar interpolation
    REAL(DFP), INTENT(INOUT) :: mat4(:, :, :, :)
    !! work array; its sizes are at least
    !! `test%nns`, `trial%nns`, `test%nsd`, `test%nsd`
    INTEGER(I4B), INTENT(IN) :: opt(1)
    !! block layout, 1 or 2
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! diffusion matrix
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE DiffusionMatrix15_
END INTERFACE DiffusionMatrix_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE DiffusionMatrix_Method
