!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Write a CSR matrix to a simple text file

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRWriteText
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix is
!   | 4 -1.5 0 |
!   | 2  5   3 |
!   | 0  0   6 |
REAL(DFP) :: a(6), b(6)
INTEGER(I4B) :: ja(6), ia(4), jb(6), ib(4), n, ierr, u
CHARACTER(80) :: line

a = [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 3, 3]
ia = [1, 3, 6, 7]
OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: ifmt = 15 gives 15 digits
CALL CSRWriteText(3, a, ja, ia, 15, u, ierr)
CALL OK(ierr .EQ. 0, "success")
REWIND (u)
READ (u, *) n
READ (u, *) ib
READ (u, *) jb
READ (u, *) b
CALL OK(n .EQ. 3, "number of rows")
CALL OK(ALL(ib .EQ. [1, 3, 6, 7]), &
        "row starts")
CALL OK(ALL(jb .EQ. [1, 2, 1, 2, 3, 3]), &
        "column indices")
CALL OK(ALL(ABS(b - &
            [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, &
              6.0_DFP]) .LT. tol), &
        "values")

! Test 2: ifmt = 203 gives three digits after the decimal point
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSRWriteText(3, a, ja, ia, 203, u, ierr)
REWIND (u)
READ (u, "(///, A)") line
CALL OK(line(1:16) .EQ. "   4.000  -1.500", "format of the values")

CLOSE (u)

END PROGRAM main
