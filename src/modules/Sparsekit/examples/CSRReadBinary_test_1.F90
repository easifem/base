!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Read a CSR matrix from a binary file

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRReadBinary
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix is
!   | 4 -1.5 0 |
!   | 2  5   3 |
!   | 0  0   6 |
REAL(DFP) :: a(6)
INTEGER(I4B) :: ja(6), ia(4), n, nnz, ierr, u

! Test 1: the file contains n, ia, ja and a
OPEN (NEWUNIT=u, STATUS="SCRATCH", FORM="UNFORMATTED")
WRITE (u) 3_I4B
WRITE (u) [1_I4B, 3_I4B, 6_I4B, 7_I4B]
WRITE (u) [1_I4B, 2_I4B, 1_I4B, 2_I4B, 3_I4B, 3_I4B]
WRITE (u) [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
CALL CSRReadBinary(3, 6, n, nnz, a, ja, ia, u, ierr)
CALL OK(ierr .EQ. 0 .AND. n .EQ. 3 .AND. nnz .EQ. 6, "success")
CALL OK(ALL(ia .EQ. [1, 3, 6, 7]), &
        "row starts")
CALL OK(ALL(ja .EQ. [1, 2, 1, 2, 3, 3]), &
        "column indices")
CALL OK(ALL(ABS(a - &
            [4.0_DFP, -1.5_DFP, 2.0_DFP, 5.0_DFP, 3.0_DFP, &
              6.0_DFP]) .LT. tol), &
        "values")

! Test 2: the arrays are too small
CALL CSRReadBinary(2, 6, n, nnz, a, ja, ia, u, ierr)
CALL OK(ierr .EQ. 3 .AND. n .EQ. 0, "too many rows")
CALL CSRReadBinary(3, 5, n, nnz, a, ja, ia, u, ierr)
CALL OK(ierr .EQ. 4 .AND. nnz .EQ. 6, "too many elements")

! Test 3: wrong files
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH", FORM="UNFORMATTED")
WRITE (u) 3_I4B
CALL CSRReadBinary(3, 6, n, nnz, a, ja, ia, u, ierr)
CALL OK(ierr .EQ. 2, "file too short")
CLOSE (u)
OPEN (NEWUNIT=u, STATUS="SCRATCH")

CALL CSRReadBinary(3, 6, n, nnz, a, ja, ia, u, ierr)
CALL OK(ierr .EQ. 1, "text file")

CLOSE (u)

END PROGRAM main
