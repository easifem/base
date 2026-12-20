!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of a transposed CSR matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRMatVec
USE Sparsekit, ONLY: CSRTransposeMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! The matrix in the first test is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |

! Test 1: y = TRANSPOSE(A) * x
BLOCK
  REAL(DFP) :: a(5), x(n), y(n)
  INTEGER(I4B) :: ja(5), ia(n + 1)

  a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  ja = [1, 3, 2, 1, 3]
  ia = [1, 3, 4, 6]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL CSRTransposeMatVec(n, x, y, a, ja, ia)
  CALL OK(ALL(ABS(y - [14.0_DFP, 6.0_DFP, 16.0_DFP]) .LT. tol), &
          "square matrix")
END BLOCK

! Test 2: for a symmetric matrix the product equals A * x.
! The rows are (2, 1, 0), (1, 3, 0) and (0, 0, 4).
BLOCK
  REAL(DFP) :: a(5), x(n), y(n), z(n)
  INTEGER(I4B) :: ja(5), ia(n + 1)

  a = [2.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP]
  ja = [1, 2, 1, 2, 3]
  ia = [1, 3, 5, 6]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL CSRTransposeMatVec(n, x, y, a, ja, ia)
  CALL CSRMatVec(n, x, z, a, ja, ia)
  CALL OK(ALL(ABS(y - [4.0_DFP, 7.0_DFP, 12.0_DFP]) .LT. tol), &
          "symmetric matrix")
  CALL OK(ALL(ABS(y - z) .LT. tol), "symmetric matrix: equals CSRMatVec")
END BLOCK

END PROGRAM main
