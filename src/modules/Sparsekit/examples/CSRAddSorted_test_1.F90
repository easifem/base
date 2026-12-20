!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add two CSR matrices with sorted rows

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAddSorted
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 2 |   B = | 4 0 |
!     | 0 3 |       | 5 6 |
REAL(DFP) :: a(3), b(3), c(4)
INTEGER(I4B) :: ja(3), ia(3), jb(3), ib(3), jc(4), ic(3), ierr

a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
ja = [1, 2, 2]
ia = [1, 3, 4]
b = [4.0_DFP, 5.0_DFP, 6.0_DFP]
jb = [1, 1, 2]
ib = [1, 2, 4]

! Test 1: C = A + B = | 5 2 |
!                     | 5 9 |
CALL CSRAddSorted(2, 2, 1, a, ja, ia, b, jb, ib, c, jc, ic, 4, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ic .EQ. [1, 3, 5]), &
        "row starts")
CALL OK(ALL(jc .EQ. [1, 2, 1, 2]), &
        "column indices are sorted")
CALL OK(ALL(ABS(c - [5.0_DFP, 2.0_DFP, 5.0_DFP, 9.0_DFP]) .LT. tol), &
        "values")

! Test 2: job = 0 finds only the structure
c = -1.0_DFP
jc = 0
CALL CSRAddSorted(2, 2, 0, a, ja, ia, b, jb, ib, c, jc, ic, 4, ierr)
CALL OK(ALL(jc .EQ. [1, 2, 1, 2]), &
        "job = 0: column indices")
CALL OK(ALL(ABS(c - [-1.0_DFP, -1.0_DFP, -1.0_DFP, -1.0_DFP]) .LT. tol), &
        "job = 0: values stay the same")

! Test 3: C has four elements, but there is room for three
CALL CSRAddSorted(2, 2, 1, a, ja, ia, b, jb, ib, c, jc, ic, 3, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

! Test 4: row 1 is empty in both matrices.
! The second rows are (1, 2) and (4, 0).
ia = [1, 1, 3]
ib = [1, 1, 2]
CALL CSRAddSorted(2, 2, 1, a, ja, ia, b, jb, ib, c, jc, ic, 4, ierr)
CALL OK(ALL(ic .EQ. [1, 1, 3]), &
        "empty row: row starts")
CALL OK(ALL(ABS(c(1:2) - [5.0_DFP, 2.0_DFP]) .LT. tol), &
        "empty row: values")

END PROGRAM main
