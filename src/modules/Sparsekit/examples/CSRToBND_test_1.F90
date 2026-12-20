!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to LINPACK banded format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToBND
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), abd(3, 3)
INTEGER(I4B) :: ja(7), ia(4), lowd, ml, mu, ierr

! The matrix in the tests is
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 1, 2, 3, 2, 3]
ia = [1, 3, 6, 8]

! Test 1: the routine finds the bandwidths and `lowd`
lowd = 0
CALL CSRToBND(3, a, ja, ia, 1, abd, 3, lowd, ml, mu, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ml .EQ. 1 .AND. mu .EQ. 1, "bandwidths")
CALL OK(lowd .EQ. 3, "row of the lowest diagonal")
CALL OK(ALL(ABS(abd(1, :) - [0.0_DFP, 1.0_DFP, 5.0_DFP]) .LT. tol), &
        "upper diagonal")
CALL OK(ALL(ABS(abd(2, :) - [2.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
        "main diagonal")
CALL OK(ALL(ABS(abd(3, :) - [3.0_DFP, 6.0_DFP, 0.0_DFP]) .LT. tol), &
        "lower diagonal")

! Test 2: `lowd` exceeds the first dimension of `abd`
lowd = 4
CALL CSRToBND(3, a, ja, ia, 1, abd, 3, lowd, ml, mu, ierr)
CALL OK(ierr .EQ. -1, "lowd too large")

! Test 3: three diagonals do not fit in two rows
lowd = 2
CALL CSRToBND(3, a, ja, ia, 1, abd, 3, lowd, ml, mu, ierr)
CALL OK(ierr .EQ. -2, "lowd too small")

END PROGRAM main
