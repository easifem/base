!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Read a matrix from a Harwell-Boeing file

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSCReadHarwellBoeing
USE Sparsekit, ONLY: CSCWriteHarwellBoeing
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix is
!   | 4 1 0 |
!   | 2 5 3 |
!   | 0 0 6 |
! The scratch file also has a right-hand side, an initial guess and an exact
! solution
REAL(DFP) :: a(6), b(6), v(9)
INTEGER(I4B) :: ja(6), ia(4), jb(6), ib(4)
INTEGER(I4B) :: job, nrhs, nrow, ncol, nnz, ierr, u
CHARACTER(72) :: title
CHARACTER(8) :: key
CHARACTER(3) :: mtype
CHARACTER(2) :: guesol

a = [4.0_DFP, 2.0_DFP, 1.0_DFP, 5.0_DFP, 3.0_DFP, 6.0_DFP]
ja = [1, 2, 1, 2, 2, 3]
ia = [1, 3, 5, 7]
title = "Small matrix"
key = "SMALL"
OPEN (NEWUNIT=u, STATUS="SCRATCH")
CALL CSCWriteHarwellBoeing(3, 3, a, ja, ia, [6.0_DFP, 21.0_DFP, 18.0_DFP, &
  0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 2.0_DFP, 3.0_DFP], "GX", title, key, &
"RUA", 15, 3, u)

! Test 1: job = 0 reads only the sizes and the names
title = ""
key = ""
job = 0
nrhs = 9
REWIND (u)
CALL CSCReadHarwellBoeing(3, 6, job, u, b, jb, ib, v, nrhs, guesol, nrow, &
  ncol, nnz, title, key, mtype, ierr)
CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 3 .AND. nnz .EQ. 6, "sizes")
CALL OK(nrhs .EQ. 1, "number of right-hand sides")
CALL OK(title .EQ. "Small matrix" .AND. key .EQ. "SMALL", "names")
CALL OK(mtype .EQ. "RUA", "type")

! Test 2: job = 3 reads everything
job = 3
nrhs = 9
REWIND (u)
CALL CSCReadHarwellBoeing(3, 6, job, u, b, jb, ib, v, nrhs, guesol, nrow, &
  ncol, nnz, title, key, mtype, ierr)
CALL OK(ierr .EQ. 0 .AND. job .EQ. 3, "success")
CALL OK(ALL(ib .EQ. [1, 3, 5, 7]), &
        "column pointers")
CALL OK(ALL(jb .EQ. [1, 2, 1, 2, 2, 3]), &
        "row indices")
CALL OK(ALL(ABS(b - &
            [4.0_DFP, 2.0_DFP, 1.0_DFP, 5.0_DFP, 3.0_DFP, &
              6.0_DFP]) .LT. tol), &
        "values")
CALL OK(guesol .EQ. "GX", "types of the vectors")
CALL OK(ALL(ABS(v(1:3) - [6.0_DFP, 21.0_DFP, 18.0_DFP]) .LT. tol), &
        "right-hand side")
CALL OK(ALL(ABS(v(4:6) - [0.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
        "initial guess")
CALL OK(ALL(ABS(v(7:9) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
        "exact solution")

! Test 3: the arrays are too small
job = 2
REWIND (u)
CALL CSCReadHarwellBoeing(2, 6, job, u, b, jb, ib, v, nrhs, guesol, nrow, &
  ncol, nnz, title, key, mtype, ierr)
CALL OK(ierr .EQ. 1, "too many columns")
REWIND (u)
CALL CSCReadHarwellBoeing(3, 5, job, u, b, jb, ib, v, nrhs, guesol, nrow, &
  ncol, nnz, title, key, mtype, ierr)
CALL OK(ierr .EQ. 2, "too many elements")
REWIND (u)
CALL CSCReadHarwellBoeing(2, 5, job, u, b, jb, ib, v, nrhs, guesol, nrow, &
  ncol, nnz, title, key, mtype, ierr)
CALL OK(ierr .EQ. 3, "too many columns and elements")
job = 3
nrhs = 8
REWIND (u)
CALL CSCReadHarwellBoeing(3, 6, job, u, b, jb, ib, v, nrhs, guesol, nrow, &
  ncol, nnz, title, key, mtype, ierr)
CALL OK(ierr .EQ. 5, "no room for the vectors")

CLOSE (u)

END PROGRAM main
