!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Read a matrix in the coordinate format of SMMS

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRReadSMMS
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(4)
INTEGER(I4B) :: ja(4), ia(5), n, nnz, ierr, u

! Test 1: row 2 and row 4 are empty
!   | 4 -1.5 0 0 |
!   | 0  0   0 0 |
!   | 0  2   0 5 |
!   | 0  0   0 0 |
OPEN (NEWUNIT=u, STATUS="SCRATCH")
WRITE (u, "(A)") "4"
WRITE (u, "(A)") "1 1 4.0"
WRITE (u, "(A)") "1 2 -1.5"
WRITE (u, "(A)") "3 2 2.0"
WRITE (u, "(A)") "3 4 5.0"
CALL CSRReadSMMS(4, 4, n, nnz, ia, ja, a, u, ierr)
CALL OK(ierr .EQ. 0 .AND. n .EQ. 4 .AND. nnz .EQ. 4, "success")
CALL OK(ALL(ia .EQ. [1, 3, 3, 5, 5]), &
        "row starts")
CALL OK(ALL(ja .EQ. [1, 2, 2, 4]), &
        "column indices")
CALL OK(ALL(ABS(a - [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")

! Test 2: the arrays are too small
CALL CSRReadSMMS(3, 4, n, nnz, ia, ja, a, u, ierr)
CALL OK(ierr .EQ. 3 .AND. n .EQ. 0, "too many rows")
CALL CSRReadSMMS(4, 3, n, nnz, ia, ja, a, u, ierr)
CALL OK(ierr .EQ. 4 .AND. nnz .EQ. 4, "too many elements")

! Test 3: wrong files
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSRReadSMMS(4, 4, n, nnz, ia, ja, a, u, ierr)
CALL OK(ierr .EQ. 2, "empty file")
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")
WRITE (u, "(A)") "text"
CALL CSRReadSMMS(4, 4, n, nnz, ia, ja, a, u, ierr)
CALL OK(ierr .EQ. 1, "file without numbers")
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")
WRITE (u, "(A)") "2"
WRITE (u, "(A)") "2 1 1.0"
WRITE (u, "(A)") "1 1 1.0"
CALL CSRReadSMMS(4, 4, n, nnz, ia, ja, a, u, ierr)
CALL OK(ierr .EQ. 5, "rows are not in order")
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")
WRITE (u, "(A)") "2"
WRITE (u, "(A)") "3 1 1.0"
CALL CSRReadSMMS(4, 4, n, nnz, ia, ja, a, u, ierr)
CALL OK(ierr .EQ. 6, "row index larger than n")

CLOSE (u)

END PROGRAM main
