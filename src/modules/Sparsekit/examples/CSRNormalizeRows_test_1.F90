!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Scale the rows of a CSR matrix to norm one

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRNormalizeRows
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(3), b(3)
INTEGER(I4B) :: ja(3), jb(3), ierr

a = [3.0_DFP, -4.0_DFP, 2.0_DFP]
ja = [1, 2, 2]

! Test 1: the rows are (3, -4) and (0, 2). Their 2-norms are 5 and 2.
BLOCK
  REAL(DFP) :: diag(2)
  INTEGER(I4B) :: ia(3), ib(3)

  ia = [1, 3, 4]
  CALL CSRNormalizeRows(2, 1, 2, a, ja, ia, diag, b, jb, ib, ierr)
  CALL OK(ierr .EQ. 0, "success")
  CALL OK(ALL(ABS(b - [0.6_DFP, -0.8_DFP, 1.0_DFP]) .LT. tol), &
          "values")
  CALL OK(ALL(jb .EQ. [1, 2, 2]), &
          "column indices")
  CALL OK(ALL(ib .EQ. [1, 3, 4]), &
          "row starts")
  CALL OK(ALL(ABS(diag - [0.2_DFP, 0.5_DFP]) .LT. tol), &
          "factor of each row")
END BLOCK

! Test 2: row 2 has no elements
BLOCK
  REAL(DFP) :: diag(3)
  INTEGER(I4B) :: ia(4), ib(4)

  ia = [1, 3, 3, 4]
  CALL CSRNormalizeRows(3, 1, 2, a, ja, ia, diag, b, jb, ib, ierr)
  CALL OK(ierr .EQ. 2, "row 2 is zero")
END BLOCK

END PROGRAM main
