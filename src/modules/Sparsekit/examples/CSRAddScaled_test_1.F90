!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add a multiple of a CSR matrix to another

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAddScaled
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 2 |   B = | 4 0 |
!     | 0 3 |       | 5 6 |
REAL(DFP) :: a(3), b(3), c(4)
INTEGER(I4B) :: ja(3), ia(3), jb(3), ib(3), jc(4), ic(3), iw(2), ierr

a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
ja = [1, 2, 2]
ia = [1, 3, 4]
b = [4.0_DFP, 5.0_DFP, 6.0_DFP]
jb = [1, 1, 2]
ib = [1, 2, 4]

! Test 1: C = A + 2*B = | 9  2 |
!                       | 10 15 |
! The columns of row 2 are not sorted
CALL CSRAddScaled(2, 2, a, ja, ia, 2.0_DFP, b, jb, ib, c, jc, ic, 4, iw, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ic .EQ. [1, 3, 5]), &
        "row starts")
CALL OK(ALL(jc .EQ. [1, 2, 2, 1]), &
        "column indices")
CALL OK(ALL(ABS(c - [9.0_DFP, 2.0_DFP, 15.0_DFP, 10.0_DFP]) .LT. tol), &
        "values")

! Test 2: there is room only for row 1
CALL CSRAddScaled(2, 2, a, ja, ia, 2.0_DFP, b, jb, ib, c, jc, ic, 2, iw, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

END PROGRAM main
