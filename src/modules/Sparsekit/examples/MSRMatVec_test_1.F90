!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of an MSR matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: MSRMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |

! Test 1: a(4) is not used. The off-diagonal elements start at 5.
BLOCK
  REAL(DFP) :: a(6), x(n), y(n)
  INTEGER(I4B) :: ja(6)

  a = [2.0_DFP, 3.0_DFP, 5.0_DFP, 0.0_DFP, 1.0_DFP, 4.0_DFP]
  ja = [5, 6, 6, 7, 3, 1]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL MSRMatVec(n, x, y, a, ja)
  CALL OK(ALL(ABS(y - [5.0_DFP, 6.0_DFP, 19.0_DFP]) .LT. tol), &
          "general matrix")
END BLOCK

! Test 2: only the diagonal (2, 3, 5)
BLOCK
  REAL(DFP) :: a(4), x(n), y(n)
  INTEGER(I4B) :: ja(4)

  a = [2.0_DFP, 3.0_DFP, 5.0_DFP, 0.0_DFP]
  ja = [5, 5, 5, 5]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL MSRMatVec(n, x, y, a, ja)
  CALL OK(ALL(ABS(y - [2.0_DFP, 6.0_DFP, 15.0_DFP]) .LT. tol), &
          "diagonal matrix")
END BLOCK

END PROGRAM main
