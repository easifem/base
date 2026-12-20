!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of a CSR matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |

! Test 1: square matrix
BLOCK
  REAL(DFP) :: a(5), x(n), y(n)
  INTEGER(I4B) :: ja(5), ia(n + 1)

  a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  ja = [1, 3, 2, 1, 3]
  ia = [1, 3, 4, 6]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL CSRMatVec(n, x, y, a, ja, ia)
  CALL OK(ALL(ABS(y - [5.0_DFP, 6.0_DFP, 19.0_DFP]) .LT. tol), &
          "square matrix")
END BLOCK

! Test 2: 2 x 3 matrix with rows (1, 0, 2) and (0, -3, 0)
BLOCK
  REAL(DFP) :: a(3), x(3), y(2)
  INTEGER(I4B) :: ja(3), ia(3)

  a = [1.0_DFP, 2.0_DFP, -3.0_DFP]
  ja = [1, 3, 2]
  ia = [1, 3, 4]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL CSRMatVec(2, x, y, a, ja, ia)
  CALL OK(ALL(ABS(y - [7.0_DFP, -6.0_DFP]) .LT. tol), &
          "rectangular matrix")
END BLOCK

! Test 3: row 2 has no elements, so y(2) is zero
BLOCK
  REAL(DFP) :: a(2), x(n), y(n)
  INTEGER(I4B) :: ja(2), ia(n + 1)

  a = [1.0_DFP, 2.0_DFP]
  ja = [1, 2]
  ia = [1, 2, 2, 3]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL CSRMatVec(n, x, y, a, ja, ia)
  CALL OK(ALL(ABS(y - [1.0_DFP, 0.0_DFP, 4.0_DFP]) .LT. tol), &
          "empty row")
END BLOCK

END PROGRAM main
