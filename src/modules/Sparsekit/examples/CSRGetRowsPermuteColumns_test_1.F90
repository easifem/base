!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract rows of a CSR matrix and permute its columns

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetRowsPermuteColumns
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), b(5)
INTEGER(I4B) :: ja(5), ia(4), jb(5), ib(4), cperm(3), rperm(3)

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: `rperm` is the inverse of `cperm`, so the permutation is symmetric
!   | 5 4 0 |
!   | 1 2 0 |
!   | 0 0 3 |
cperm = [2, 3, 1]
rperm = [3, 1, 2]
CALL CSRGetRowsPermuteColumns(1, 3, a, ja, ia, b, jb, ib, cperm, rperm, &
                              1, 1, 1)
CALL OK(ALL(ABS(b - &
            [4.0_DFP, 5.0_DFP, 2.0_DFP, 1.0_DFP, 3.0_DFP]) .LT. tol), &
        "symmetric permutation: values")
CALL OK(ALL(jb .EQ. [2, 1, 2, 1, 3]), &
        "symmetric permutation: column indices")
CALL OK(ALL(ib .EQ. [1, 3, 5, 6]), &
        "symmetric permutation: row starts")

! Test 2: extract only row rperm(1) = 3, without moving the columns
cperm = [1, 2, 3]
CALL CSRGetRowsPermuteColumns(1, 1, a, ja, ia, b, jb, ib, cperm, rperm, &
                              1, 1, 1)
CALL OK(ALL(ABS(b(1:2) - [4.0_DFP, 5.0_DFP]) .LT. tol), &
        "one row: values")
CALL OK(ALL(jb(1:2) .EQ. [1, 3]), &
        "one row: column indices")
CALL OK(ALL(ib(1:2) .EQ. [1, 3]), &
        "one row: row starts")

END PROGRAM main
