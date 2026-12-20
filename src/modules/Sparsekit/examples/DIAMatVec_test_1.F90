!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of a DIA matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: DIAMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! The matrix in the first test is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |

! Test 1: the entries 99 are outside the matrix and are not read
BLOCK
  REAL(DFP) :: diag(n, 3), x(n), y(n)
  INTEGER(I4B) :: ioff(3)

  diag(:, 1) = [2.0_DFP, 3.0_DFP, 5.0_DFP]
  diag(:, 2) = [1.0_DFP, 99.0_DFP, 99.0_DFP]
  diag(:, 3) = [99.0_DFP, 99.0_DFP, 4.0_DFP]
  ioff = [0, 2, -2]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL DIAMatVec(n, x, y, diag, n, 3, ioff)
  CALL OK(ALL(ABS(y - [5.0_DFP, 6.0_DFP, 19.0_DFP]) .LT. tol), &
          "general matrix")
END BLOCK

! Test 2: tridiagonal matrix with 2 on the diagonal and -1 next to it
BLOCK
  REAL(DFP) :: diag(n, 3), x(n), y(n)
  INTEGER(I4B) :: ioff(3)

  diag(:, 1) = -1.0_DFP
  diag(:, 2) = 2.0_DFP
  diag(:, 3) = -1.0_DFP
  ioff = [-1, 0, 1]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL DIAMatVec(n, x, y, diag, n, 3, ioff)
  CALL OK(ALL(ABS(y - [0.0_DFP, 0.0_DFP, 4.0_DFP]) .LT. tol), &
          "tridiagonal matrix")
END BLOCK

END PROGRAM main
