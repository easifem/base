!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to a modified sparse row matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToMSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! Test 1: the matrix is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
BLOCK
  REAL(DFP) :: a(5), ao(6), wk(3)
  INTEGER(I4B) :: ja(5), ia(4), jao(6), iwk(4)

  a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
  ja = [1, 3, 2, 1, 3]
  ia = [1, 3, 4, 6]
  CALL CSRToMSR(3, a, ja, ia, ao, jao, wk, iwk)
  CALL OK(ALL(ABS(ao(1:3) - [2.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
          "diagonal")
  CALL OK(ALL(ABS(ao(5:6) - [1.0_DFP, 4.0_DFP]) .LT. tol), &
          "other elements")
  CALL OK(ALL(jao(1:4) .EQ. [5, 6, 6, 7]), &
          "row starts")
  CALL OK(ALL(jao(5:6) .EQ. [3, 1]), &
          "column indices")
END BLOCK

! Test 2: A(1, 1) is missing. The rows are (0, 1) and (2, 3).
BLOCK
  REAL(DFP) :: a(3), ao(5), wk(2)
  INTEGER(I4B) :: ja(3), ia(3), jao(5), iwk(3)

  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ja = [2, 1, 2]
  ia = [1, 2, 4]
  CALL CSRToMSR(2, a, ja, ia, ao, jao, wk, iwk)
  CALL OK(ALL(ABS(ao(1:2) - [0.0_DFP, 3.0_DFP]) .LT. tol), &
          "missing diagonal element is zero")
  CALL OK(ALL(ABS(ao(4:5) - [1.0_DFP, 2.0_DFP]) .LT. tol), &
          "missing diagonal element: other elements")
  CALL OK(ALL(jao .EQ. [4, 5, 6, 2, 1]), &
          "missing diagonal element: pointers and columns")
END BLOCK

END PROGRAM main
