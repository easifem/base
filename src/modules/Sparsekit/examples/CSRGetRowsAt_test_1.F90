!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract rows of a CSR matrix to a given position

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetRowsAt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), b(5)
INTEGER(I4B) :: ja(5), ia(4), jb(5), ib(3), perm(3)

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
perm = [3, 1, 2]

! Test 1: extract the rows perm(1) = 3 and perm(2) = 1
CALL CSRGetRowsAt(1, 2, a, ja, ia, b, jb, ib, perm, 1, 1)
CALL OK(ALL(ABS(b(1:4) - [4.0_DFP, 5.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jb(1:4) .EQ. [1, 3, 1, 3]), &
        "column indices")
CALL OK(ALL(ib .EQ. [1, 3, 5]), &
        "row starts")

! Test 2: ipos = 2 leaves one element free before the result
b = 0.0_DFP
jb = 0
CALL CSRGetRowsAt(1, 2, a, ja, ia, b, jb, ib, perm, 2, 1)
CALL OK(ALL(ABS(b - &
            [0.0_DFP, 4.0_DFP, 5.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "ipos = 2: values")
CALL OK(ALL(jb .EQ. [0, 1, 3, 1, 3]), &
        "ipos = 2: column indices")
CALL OK(ALL(ib .EQ. [2, 4, 6]), &
        "ipos = 2: row starts")

END PROGRAM main
