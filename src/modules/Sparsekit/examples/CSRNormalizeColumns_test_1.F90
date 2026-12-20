!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Scale the columns of a CSR matrix to norm one

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRNormalizeColumns
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(3), b(3), diag(2)
INTEGER(I4B) :: ja(3), ia(3), jb(3), ib(3), ierr

! Test 1: the rows are (3, 0) and (4, 2). The 2-norms of the columns are
! 5 and 2.
a = [3.0_DFP, 4.0_DFP, 2.0_DFP]
ja = [1, 1, 2]
ia = [1, 2, 4]
CALL CSRNormalizeColumns(2, 1, 2, a, ja, ia, diag, b, jb, ib, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(b - [0.6_DFP, 0.8_DFP, 1.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jb .EQ. [1, 1, 2]), &
        "column indices")
CALL OK(ALL(ib .EQ. [1, 2, 4]), &
        "row starts")
CALL OK(ALL(ABS(diag - [0.2_DFP, 0.5_DFP]) .LT. tol), &
        "factor of each column")

! Test 2: the rows are (3, 0) and (4, 0), so column 2 is zero
ia = [1, 2, 3]
CALL CSRNormalizeColumns(2, 1, 2, a, ja, ia, diag, b, jb, ib, ierr)
CALL OK(ierr .EQ. 2, "column 2 is zero")

END PROGRAM main
