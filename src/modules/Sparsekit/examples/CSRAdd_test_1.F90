!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add two CSR matrices

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAdd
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

! Test 1: C = A + B = | 5 2 |
!                     | 5 9 |
! The columns of row 2 are not sorted
CALL CSRAdd(2, 2, 1, a, ja, ia, b, jb, ib, c, jc, ic, 4, iw, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ic .EQ. [1, 3, 5]), &
        "row starts")
CALL OK(ALL(jc .EQ. [1, 2, 2, 1]), &
        "column indices")
CALL OK(ALL(ABS(c - [5.0_DFP, 2.0_DFP, 9.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")

! Test 2: job = 0 finds only the structure
c = -1.0_DFP
jc = 0
CALL CSRAdd(2, 2, 0, a, ja, ia, b, jb, ib, c, jc, ic, 4, iw, ierr)
CALL OK(ALL(jc .EQ. [1, 2, 2, 1]), &
        "job = 0: column indices")
CALL OK(ALL(ABS(c - [-1.0_DFP, -1.0_DFP, -1.0_DFP, -1.0_DFP]) .LT. tol), &
        "job = 0: values stay the same")

! Test 3: C has four elements, but there is room for three
CALL CSRAdd(2, 2, 1, a, ja, ia, b, jb, ib, c, jc, ic, 3, iw, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

END PROGRAM main
