!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Permute the rows and columns of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRPermute
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), jao(5), iao(4), perm(3), qperm(3)

! Index 1 moves to 2, index 2 to 3, and index 3 to 1
!   | 2 0 1 |    | 5 4 0 |
!   | 0 3 0 |    | 1 2 0 |
!   | 4 0 5 |    | 0 0 3 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
perm = [2, 3, 1]
qperm = [1, 2, 3]

! Test 1: job = 1 uses `perm` for rows and columns
CALL CSRPermute(3, a, ja, ia, ao, jao, iao, perm, qperm, 1)
CALL OK(ALL(ABS(ao - &
            [4.0_DFP, 5.0_DFP, 2.0_DFP, 1.0_DFP, 3.0_DFP]) .LT. tol), &
        "symmetric permutation: values")
CALL OK(ALL(jao .EQ. [2, 1, 2, 1, 3]), &
        "symmetric permutation: column indices")
CALL OK(ALL(iao .EQ. [1, 3, 5, 6]), &
        "symmetric permutation: row starts")

! Test 2: job = 3 uses `qperm` for the columns. Here they do not move.
CALL CSRPermute(3, a, ja, ia, ao, jao, iao, perm, qperm, 3)
CALL OK(ALL(ABS(ao - &
            [4.0_DFP, 5.0_DFP, 2.0_DFP, 1.0_DFP, 3.0_DFP]) .LT. tol), &
        "only the rows move: values")
CALL OK(ALL(jao .EQ. [1, 3, 1, 3, 2]), &
        "only the rows move: column indices")
CALL OK(ALL(iao .EQ. [1, 3, 5, 6]), &
        "only the rows move: row starts")

END PROGRAM main
