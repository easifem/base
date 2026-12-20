!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Write a CSR matrix to a binary file

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRWriteBinary
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The matrix is
!   | 4 -1.5 0 |
!   | 2  5   3 |
!   | 0  0   6 |
REAL(DFP) :: a(6), b(6)
INTEGER(I4B) :: ja(6), ia(4), jb(6), ib(4), n, ierr, u

a = [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 3, 3]
ia = [1, 3, 6, 7]

! Test 1: the file contains n, ia, ja and a. The values do not change.
OPEN (NEWUNIT=u, STATUS="SCRATCH", FORM="UNFORMATTED")
CALL CSRWriteBinary(3, a, ja, ia, u, ierr)
CALL OK(ierr .EQ. 0, "success")
REWIND (u)
READ (u) n
READ (u) ib
READ (u) jb
READ (u) b
CALL OK(n .EQ. 3, "number of rows")
CALL OK(ALL(ib .EQ. [1, 3, 6, 7]), &
        "row starts")
CALL OK(ALL(jb .EQ. [1, 2, 1, 2, 3, 3]), &
        "column indices")
CALL OK(ALL(b .EQ. a), "values")

! Test 2: a text file is not a binary file
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSRWriteBinary(3, a, ja, ia, u, ierr)
CALL OK(ierr .EQ. 1, "wrong type of file")

CLOSE (u)

END PROGRAM main
