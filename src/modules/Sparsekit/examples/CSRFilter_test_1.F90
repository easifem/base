!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Remove small elements from a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRFilter
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(4), b(4)
INTEGER(I4B) :: ja(4), ia(3), jb(4), ib(3), ierr

! The rows of the matrix are (4, -0.1, 3) and (0.5, 0, 0)
a = [4.0_DFP, -0.1_DFP, 3.0_DFP, 0.5_DFP]
ja = [1, 2, 3, 1]
ia = [1, 4, 5]

! Test 1: job = 1 keeps elements with a magnitude larger than 1
CALL CSRFilter(2, 1, 1.0_DFP, a, ja, ia, b, jb, ib, 4, ierr)
CALL OK(ierr .EQ. 0, "job = 1: success")
CALL OK(ALL(ib .EQ. [1, 3, 3]), &
        "job = 1: row starts")
CALL OK(ALL(ABS(b(1:2) - [4.0_DFP, 3.0_DFP]) .LT. tol), &
        "job = 1: values")
CALL OK(ALL(jb(1:2) .EQ. [1, 3]), &
        "job = 1: column indices")

! Test 2: job = 2 compares with 0.1 times the 2-norm of the row.
! The limits are about 0.5 and 0.05.
CALL CSRFilter(2, 2, 0.1_DFP, a, ja, ia, b, jb, ib, 4, ierr)
CALL OK(ALL(ib .EQ. [1, 3, 4]), &
        "job = 2: row starts")
CALL OK(ALL(ABS(b(1:3) - [4.0_DFP, 3.0_DFP, 0.5_DFP]) .LT. tol), &
        "job = 2: values")

! Test 3: job = 3 compares with 0.9 times the largest magnitude of the row.
! The limits are 3.6 and 0.45.
CALL CSRFilter(2, 3, 0.9_DFP, a, ja, ia, b, jb, ib, 4, ierr)
CALL OK(ALL(ib .EQ. [1, 2, 3]), &
        "job = 3: row starts")
CALL OK(ALL(ABS(b(1:2) - [4.0_DFP, 0.5_DFP]) .LT. tol), &
        "job = 3: values")

! Test 4: the result has two elements in row 1, but there is room for one
CALL CSRFilter(2, 1, 1.0_DFP, a, ja, ia, b, jb, ib, 1, ierr)
CALL OK(ierr .EQ. 1, "arrays too small: stops in row 1")

END PROGRAM main
