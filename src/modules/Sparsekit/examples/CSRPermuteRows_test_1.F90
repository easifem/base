!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Permute the rows of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRPermuteRows
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), jao(5), iao(4), perm(3)

! Row 1 moves to row 2, row 2 to row 3, and row 3 to row 1
!   | 2 0 1 |    | 4 0 5 |
!   | 0 3 0 |    | 2 0 1 |
!   | 4 0 5 |    | 0 3 0 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
perm = [2, 3, 1]

! Test 1: job = 1 also computes the values
CALL CSRPermuteRows(3, a, ja, ia, ao, jao, iao, perm, 1)
CALL OK(ALL(ABS(ao - &
            [4.0_DFP, 5.0_DFP, 2.0_DFP, 1.0_DFP, 3.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 3, 1, 3, 2]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 5, 6]), &
        "row starts")

! Test 2: job = 0 computes only the pattern
ao = 0.0_DFP
jao = 0
CALL CSRPermuteRows(3, a, ja, ia, ao, jao, iao, perm, 0)
CALL OK(ALL(jao .EQ. [1, 3, 1, 3, 2]), &
        "only the pattern: column indices")
CALL OK(ALL(ABS(ao) .LT. tol), "only the pattern: values stay the same")

END PROGRAM main
