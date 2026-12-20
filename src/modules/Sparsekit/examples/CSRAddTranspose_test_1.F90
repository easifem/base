!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add or subtract the transpose of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAddTranspose
USE Sparsekit, ONLY: CSRToDense
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 2 0 |   TRANSPOSE(B) = | 4 0 6 |
!     | 0 3 0 |                  | 0 5 0 |
! The size of B is 3 x 2
REAL(DFP) :: a(3), b(3), c(4), dns(2, 3)
INTEGER(I4B) :: ja(3), ia(3), jb(3), ib(4), jc(4), ic(4), iw(3), ierr

a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
ja = [1, 2, 2]
ia = [1, 3, 4]
b = [4.0_DFP, 5.0_DFP, 6.0_DFP]
jb = [1, 2, 1]
ib = [1, 2, 3, 4]

! Test 1: A + TRANSPOSE(B) = | 5 2 6 |
!                            | 0 8 0 |
CALL CSRAddTranspose(2, 3, 1, a, ja, ia, b, jb, ib, c, jc, ic, 4, iw, ierr)
CALL OK(ierr .EQ. 0, "sum: success")
CALL OK(ALL(ic(1:3) .EQ. [1, 4, 5]), &
        "sum: row starts")
CALL CSRToDense(2, 3, c, jc, ic, dns, 2, ierr)
CALL OK(ALL(ABS(dns(1, :) - [5.0_DFP, 2.0_DFP, 6.0_DFP]) .LT. tol), &
        "sum: row 1")
CALL OK(ALL(ABS(dns(2, :) - [0.0_DFP, 8.0_DFP, 0.0_DFP]) .LT. tol), &
        "sum: row 2")

! Test 2: A - TRANSPOSE(B) = | -3  2 -6 |
!                            |  0 -2  0 |
CALL CSRAddTranspose(2, 3, -1, a, ja, ia, b, jb, ib, c, jc, ic, 4, iw, ierr)
CALL OK(ierr .EQ. 0, "difference: success")
CALL CSRToDense(2, 3, c, jc, ic, dns, 2, ierr)
CALL OK(ALL(ABS(dns(1, :) - [-3.0_DFP, 2.0_DFP, -6.0_DFP]) .LT. tol), &
        "difference: row 1")
CALL OK(ALL(ABS(dns(2, :) - [0.0_DFP, -2.0_DFP, 0.0_DFP]) .LT. tol), &
        "difference: row 2")

! Test 3: A and B have three elements, but there is room for two
CALL CSRAddTranspose(2, 3, 1, a, ja, ia, b, jb, ib, c, jc, ic, 2, iw, ierr)
CALL OK(ierr .EQ. -1, "no room for A or B")

! Test 4: C has four elements, but there is room for three
CALL CSRAddTranspose(2, 3, 1, a, ja, ia, b, jb, ib, c, jc, ic, 3, iw, ierr)
CALL OK(ierr .EQ. 1, "no room for C: stops in row 1")

END PROGRAM main
