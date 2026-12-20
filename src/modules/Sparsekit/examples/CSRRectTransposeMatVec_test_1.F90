!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of a transposed rectangular CSR matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRRectTransposeMatVec
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: A has the rows (1, 0, 2) and (0, -3, 0)
BLOCK
  REAL(DFP) :: a(3), x(2), y(3)
  INTEGER(I4B) :: ja(3), ia(3)

  a = [1.0_DFP, 2.0_DFP, -3.0_DFP]
  ja = [1, 3, 2]
  ia = [1, 3, 4]
  x = [1.0_DFP, 2.0_DFP]
  CALL CSRRectTransposeMatVec(3, 2, x, y, a, ja, ia)
  CALL OK(ALL(ABS(y - [1.0_DFP, -6.0_DFP, 2.0_DFP]) .LT. tol), &
          "more columns than rows")
END BLOCK

! Test 2: A has the rows (1, 0), (0, 2) and (3, 0)
BLOCK
  REAL(DFP) :: a(3), x(3), y(2)
  INTEGER(I4B) :: ja(3), ia(4)

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ja = [1, 2, 1]
  ia = [1, 2, 3, 4]
  x = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL CSRRectTransposeMatVec(2, 3, x, y, a, ja, ia)
  CALL OK(ALL(ABS(y - [10.0_DFP, 4.0_DFP]) .LT. tol), &
          "more rows than columns")
END BLOCK

END PROGRAM main
