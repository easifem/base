!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Permute the columns of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRPermuteColumns
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), jao(5), iao(4), perm(3)

! Column 1 moves to column 2, column 2 to column 3, and column 3 to column 1
!   | 2 0 1 |    | 1 2 0 |
!   | 0 3 0 |    | 0 0 3 |
!   | 4 0 5 |    | 5 4 0 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
perm = [2, 3, 1]

! Test 1: the order of the elements stays the same, so the columns of the
! result are not sorted
CALL CSRPermuteColumns(3, a, ja, ia, ao, jao, iao, perm, 1)
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [2, 1, 3, 2, 1]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 4, 6]), &
        "row starts")

! Test 2: job = 0 computes only the column indices
ao = 0.0_DFP
jao = 0
CALL CSRPermuteColumns(3, a, ja, ia, ao, jao, iao, perm, 0)
CALL OK(ALL(jao .EQ. [2, 1, 3, 2, 1]), &
        "only the pattern: column indices")
CALL OK(ALL(ABS(ao) .LT. tol), "only the pattern: values stay the same")

END PROGRAM main
