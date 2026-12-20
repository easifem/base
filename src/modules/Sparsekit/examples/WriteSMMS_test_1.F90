!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Write a matrix in the coordinate format of SMMS

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: WriteSMMS
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix is
!   | 4 -1.5 0 |
!   | 2  5   3 |
!   | 0  0   6 |
REAL(DFP) :: a(6), x(6)
INTEGER(I4B) :: ja(6), ia(4), i(6), j(6), k, n, u

a = [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 3, 3]
ia = [1, 3, 6, 7]
OPEN (NEWUNIT=u, STATUS="SCRATCH")

! Test 1: CSR format, all rows
CALL WriteSMMS(3, 1, 3, 0, a, ja, ia, u)
REWIND (u)
READ (u, *) n
READ (u, *) (i(k), j(k), x(k), k=1, 6)
CALL OK(n .EQ. 3, "number of rows")
CALL OK(ALL(i .EQ. [1, 1, 2, 2, 2, 3]), &
        "row indices")
CALL OK(ALL(j .EQ. [1, 2, 1, 2, 3, 3]), &
        "column indices")
CALL OK(ALL(ABS(x - &
            [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, &
              6.0_DFP]) .LT. tol), &
        "values")

! Test 2: the same arrays in CSC format give the transposed matrix
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL WriteSMMS(3, 1, 3, 1, a, ja, ia, u)
REWIND (u)
READ (u, *) n
READ (u, *) (i(k), j(k), x(k), k=1, 6)
CALL OK(ALL(i .EQ. [1, 2, 1, 2, 3, 3]), &
        "CSC: row indices")
CALL OK(ALL(j .EQ. [1, 1, 2, 2, 2, 3]), &
        "CSC: column indices")

! Test 3: row 2 of a matrix in MSR format, with the diagonal element first
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL WriteSMMS(3, 2, 2, 10, [4.0_DFP, 5.0_DFP, 6.0_DFP, 0.0_DFP, -1.5_DFP, &
  2.0_DFP, 3.0_DFP], [5, 6, 8, 8, 2, 1, 3], [5, 6, 8, 8, 2, 1, 3], u)
REWIND (u)
READ (u, *) n
READ (u, *) (i(k), j(k), x(k), k=1, 3)
CALL OK(ALL(i(1:3) .EQ. [2, 2, 2]), &
        "MSR: row indices")
CALL OK(ALL(j(1:3) .EQ. [2, 1, 3]), &
        "MSR: column indices")
CALL OK(ALL(ABS(x(1:3) - [5.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "MSR: values")

CLOSE (u)

END PROGRAM main
