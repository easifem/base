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
! date: 2021-04-03
! summary: Determinant and inverse of small square matrices.
!
! This module contains the generic function `DET` and the generic
! subroutine `INV`. Use them for small matrices, such as Jacobians
! in finite element computations.
!
! - `DET` uses closed-form formulas for sizes 1 to 5. It uses
!   Gaussian elimination with partial pivoting for larger sizes.
! - `INV` uses the adjugate for sizes 1 to 4. It uses Gauss-Jordan
!   elimination with partial pivoting for larger sizes.
! - Both accept a single matrix `A(:, :)`. They also accept a batch
!   `A(:, :, :)`, where the last index is the batch index.
!
! For large matrices, an LU decomposition from the LAPACK interface
! of easifem is faster.

MODULE InvUtility
USE GlobalData, ONLY: DFP
IMPLICIT NONE
PRIVATE

PUBLIC :: DET
PUBLIC :: INV

!----------------------------------------------------------------------------
!                                                         Det@InverseMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns the determinant of a small square matrix.
!
! Returns the determinant of the square matrix `A`.
!
! The routine picks its method from `SIZE(A, 1)`.
!
! 1. Sizes 1 to 4 use closed-form formulas.
! 2. Size 5 expands along the first row.
! 3. Other sizes use Gaussian elimination with partial pivoting.
!
! @note
! `A` must be square. The routine does not check this.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - determinant of `A`
!
! Formula:
!   $$\mathrm{ans} = \det(A) = \sum_{k=1}^{n} (-1)^{1+k}\,
!     A_{1k}\, M_{1k}$$
!   where $M_{1k}$ is the determinant of `A` without row 1 and
!   column `k`.
!
! Examples
!
! - [test 1](|base|InvUtility/examples/Det_test_1.F90)
!   sizes 1 to 4
! - [test 2](|base|InvUtility/examples/Det_test_2.F90)
!   properties, singular and 5 x 5 matrices
! - [test 5](|base|InvUtility/examples/Det_test_5.F90)
!   sizes above 5
!
! See also: [[InvUtility:obj_Inv1]]

INTERFACE DET
  MODULE PURE FUNCTION obj_Det1(A) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: A(:, :)
    !! square matrix, `SIZE(A, 1) = SIZE(A, 2)`
    REAL(DFP) :: Ans
    !! determinant of `A`
  END FUNCTION obj_Det1
END INTERFACE DET

!----------------------------------------------------------------------------
!                                                        Det@InverseMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns the determinants of a batch of small matrices.
!
! Returns the determinant of each matrix `A(:, :, k)`.
! The last index `k` is the batch index.
!
! The routine allocates the result with size `SIZE(A, 3)`.
! Each matrix follows the same size rules as a single matrix passed
! to `DET`.
!
! @note
! Each matrix `A(:, :, k)` must be square. The routine does not check
! this.
! @endnote
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE, rank(1) - determinants,
!     `SIZE(ans) = SIZE(A, 3)`
!
! Formula:
!   $$\mathrm{ans}_k = \det\left(A_{:,:,k}\right),
!     \quad k = 1, \ldots, \mathrm{SIZE}(A, 3)$$
!
! Examples
!
! - [test 3](|base|InvUtility/examples/Det_test_3.F90)
!   batch of 2 x 2 matrices
! - [test 4](|base|InvUtility/examples/Det_test_4.F90)
!   batches of 3 x 3 and 4 x 4 matrices
!
! See also: [[InvUtility:obj_Det1]]

INTERFACE DET
  MODULE PURE FUNCTION obj_Det2(A) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: A(:, :, :)
    !! batch of square matrices, `SIZE(A, 1) = SIZE(A, 2)`
    !! the last index is the batch index
    REAL(DFP), ALLOCATABLE :: Ans(:)
    !! determinants, `SIZE(Ans) = SIZE(A, 3)`
  END FUNCTION obj_Det2
END INTERFACE DET

!----------------------------------------------------------------------------
!                                                        INV@InverseMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-18
! summary: Computes the inverse of a small square matrix.
!
! Computes the inverse of the square matrix `A` and stores it in
! `invA`.
!
! The routine picks its method from `SIZE(A, 1)`.
!
! 1. Sizes 1 to 4 divide the adjugate of `A` by its determinant.
!    The adjugate is the transpose of the cofactor matrix.
! 2. Other sizes use Gauss-Jordan elimination with partial pivoting.
!
! The routine first scales the rows and columns of `A`. The largest
! entry of each column is then between 1 and 2. This makes the test
! for a singular matrix independent of the scale of `A`.
!
! If `A` is singular, the routine sets `invA` to zero. It raises no
! error. The test uses `Zero` of `GlobalData`, which is about the
! machine epsilon.
!
! 1. For sizes 1 to 4, `A` is singular when the determinant of the
!    scaled matrix is below `Zero` in absolute value.
! 2. For other sizes, `A` is singular when a pivot of the scaled matrix
!    is below `10 * SIZE(A, 1) * Zero` in absolute value.
!
! @note
! `A` must be square. The routine does not check this.
! @endnote
!
! @note
! Allocate `invA` before the call. It can be larger than `A`. Let `n` be
! `SIZE(A, 1)`. The routine writes only `invA(1:n, 1:n)`.
! @endnote
!
! Changes:
!   - 2026-12-12: `invA` can be larger than `A` for all sizes.
!   - 2026-12-12: The test for a singular matrix ignores the scale of
!     `A`. Regular matrices with small entries no longer give zero.
!
! Formula:
!   $$A^{-1} = \frac{1}{\det(A)}\, C^{T}, \quad
!     C_{ij} = (-1)^{i+j} M_{ij}$$
!   where $M_{ij}$ is the determinant of `A` without row `i` and
!   column `j`.
!
! Examples
!
! - [test 1](|base|InvUtility/examples/Inv_test_1.F90)
!   sizes 1 to 3
! - [test 2](|base|InvUtility/examples/Inv_test_2.F90)
!   4 x 4 and singular matrices
! - [test 4](|base|InvUtility/examples/Inv_test_4.F90)
!   sizes above 4
! - [test 5](|base|InvUtility/examples/Inv_test_5.F90)
!   small entries and badly scaled rows or columns
! - [test 6](|base|InvUtility/examples/Inv_test_6.F90)
!   `invA` larger than `A`
!
! See also: [[InvUtility:obj_Det1]]

INTERFACE INV
  MODULE PURE SUBROUTINE obj_Inv1(invA, A)
    REAL(DFP), INTENT(INOUT) :: invA(:, :)
    !! inverse of `A`, at least as large as `A`
    REAL(DFP), INTENT(IN) :: A(:, :)
    !! square matrix, `SIZE(A, 1) = SIZE(A, 2)`
  END SUBROUTINE obj_Inv1
END INTERFACE INV

!----------------------------------------------------------------------------
!                                                         INV@InverseMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-18
! summary: Computes the inverses of a batch of small matrices.
!
! Computes the inverse of each matrix `A(:, :, k)` and stores it in
! `invA(:, :, k)`. The last index `k` is the batch index.
!
! The routine inverts each slice as if you passed it alone to `INV`,
! so the same rules apply. A singular matrix gives a zero slice.
!
! @note
! Each matrix `A(:, :, k)` must be square. Allocate `invA` before the
! call. It can be larger than `A`.
! @endnote
!
! Formula:
!   $$\mathrm{invA}_{:,:,k} = \left(A_{:,:,k}\right)^{-1},
!     \quad k = 1, \ldots, \mathrm{SIZE}(A, 3)$$
!
! Examples
!
! - [test 3](|base|InvUtility/examples/Inv_test_3.F90)
!   batch of 3 x 3 matrices
!
! See also: [[InvUtility:obj_Inv1]]

INTERFACE INV
  MODULE PURE SUBROUTINE obj_Inv2(invA, A)
    REAL(DFP), INTENT(INOUT) :: invA(:, :, :)
    !! inverses, at least as large as `A`
    REAL(DFP), INTENT(IN) :: A(:, :, :)
    !! batch of square matrices, `SIZE(A, 1) = SIZE(A, 2)`
    !! the last index is the batch index
  END SUBROUTINE obj_Inv2
END INTERFACE INV

END MODULE InvUtility
