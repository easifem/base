!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of an ELL matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: ELLMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |

! Test 1: row 2 is padded with a zero in column 2
BLOCK
  REAL(DFP) :: a(n, 2), x(n), y(n)
  INTEGER(I4B) :: ja(n, 2)

  a(:, 1) = [2.0_DFP, 3.0_DFP, 4.0_DFP]
  a(:, 2) = [1.0_DFP, 0.0_DFP, 5.0_DFP]
  ja(:, 1) = [1, 2, 1]
  ja(:, 2) = [3, 2, 3]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL ELLMatVec(n, x, y, n, 2, a, ja)
  CALL OK(ALL(ABS(y - [5.0_DFP, 6.0_DFP, 19.0_DFP]) .LT. tol), &
          "general matrix")
END BLOCK

! Test 2: the arrays have one row more than the matrix
BLOCK
  REAL(DFP) :: a(4, 2), x(n), y(n)
  INTEGER(I4B) :: ja(4, 2)

  a(:, 1) = [2.0_DFP, 3.0_DFP, 4.0_DFP, 99.0_DFP]
  a(:, 2) = [1.0_DFP, 0.0_DFP, 5.0_DFP, 99.0_DFP]
  ja(:, 1) = [1, 2, 1, 0]
  ja(:, 2) = [3, 2, 3, 0]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL ELLMatVec(n, x, y, 4, 2, a, ja)
  CALL OK(ALL(ABS(y - [5.0_DFP, 6.0_DFP, 19.0_DFP]) .LT. tol), &
          "first dimension larger than n")
END BLOCK

END PROGRAM main
