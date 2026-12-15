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
! date: 2023-06-12
! summary: Routines related to linear algebra.
!
! This module holds helpers for linear algebra.
! It has two functions:
!
! - [[HilbertMatrix]] returns the Hilbert matrix of size `n x n`.
! - [[InvHilbertMatrix]] returns its inverse from a closed-form formula.
!
! The Hilbert matrix is badly conditioned.
! It is a common test matrix for linear solvers.

MODULE LinearAlgebraUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE
PUBLIC :: InvHilbertMatrix
PUBLIC :: HilbertMatrix

!----------------------------------------------------------------------------
!                                                   InvHilbertMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-12
! summary: Returns the inverse of the Hilbert matrix of size n.
!
! Returns the inverse of the `n x n` Hilbert matrix.
! The entries come from a closed-form formula, so the function does not
! solve a linear system.
!
! The inverse is symmetric and all its entries are integers.
! The entries grow very fast with `n`.
! For large `n`, rounding errors appear in the result.
! If `n <= 0`, the result is an empty matrix.
!
! Returns:
!   Ans : REAL(DFP), rank 2 - the inverse, `SHAPE(Ans) = [n, n]`
!
! Formula:
!   $$\left(H^{-1}\right)_{ij} = (-1)^{i+j} (i+j-1)
!     \binom{n+i-1}{n-j} \binom{n+j-1}{n-i} \binom{i+j-2}{i-1}^2$$
!
! Examples
!
! - [test 1](|base|LinearAlgebraUtility/examples/InvHilbertMatrix_test_1.F90)
!   with the exact integer inverse
! - [test 2](|base|LinearAlgebraUtility/examples/InvHilbertMatrix_test_2.F90)
!   with the product of `HilbertMatrix` and `InvHilbertMatrix`
!
! See also: [[HilbertMatrix]]

INTERFACE InvHilbertMatrix
  MODULE PURE FUNCTION InvHilbertMatrix(n) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! size of the matrix
    REAL(DFP) :: Ans(n, n)
    !! the inverse of the Hilbert matrix
  END FUNCTION InvHilbertMatrix
END INTERFACE InvHilbertMatrix

!----------------------------------------------------------------------------
!                                                      HilbertMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-12
! summary: Returns the Hilbert matrix of size n.
!
! Returns the `n x n` Hilbert matrix.
! Its entry in row `i` and column `j` is `1/(i+j-1)`.
!
! The matrix is symmetric and positive definite.
! It is badly conditioned, so linear solves with it lose accuracy fast
! as `n` grows.
! If `n <= 0`, the result is an empty matrix.
!
! Returns:
!   Ans : REAL(DFP), rank 2 - the Hilbert matrix, `SHAPE(Ans) = [n, n]`
!
! Formula:
!   $$H_{ij} = \frac{1}{i+j-1}, \quad i, j = 1, \dots, n$$
!
! Examples
!
! - [test 1](|base|LinearAlgebraUtility/examples/HilbertMatrix_test_1.F90)
! - [test 2](|base|LinearAlgebraUtility/examples/InvHilbertMatrix_test_2.F90)
!   with the product of `HilbertMatrix` and `InvHilbertMatrix`
!
! See also: [[InvHilbertMatrix]]

INTERFACE HilbertMatrix
  MODULE PURE FUNCTION HilbertMatrix(n) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: n
    !! size of the matrix
    REAL(DFP) :: Ans(n, n)
    !! the Hilbert matrix
  END FUNCTION HilbertMatrix
END INTERFACE HilbertMatrix

END MODULE LinearAlgebraUtility
