!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract rows of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetRows
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), jao(5), iao(4), iperm(3)

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
iperm = [3, 1, 2]

! Test 1: extract the rows iperm(1) = 3 and iperm(2) = 1
CALL CSRGetRows(1, 2, a, ja, ia, ao, jao, iao, iperm, 1)
CALL OK(ALL(ABS(ao(1:4) - [4.0_DFP, 5.0_DFP, 2.0_DFP, 1.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao(1:4) .EQ. [1, 3, 1, 3]), &
        "column indices")
CALL OK(ALL(iao(1:3) .EQ. [1, 3, 5]), &
        "row starts")

! Test 2: extract only the row iperm(3) = 2
CALL CSRGetRows(3, 3, a, ja, ia, ao, jao, iao, iperm, 1)
CALL OK(ALL(ABS(ao(1:1) - [3.0_DFP]) .LT. tol), &
        "one row: value")
CALL OK(ALL(jao(1:1) .EQ. [2]), &
        "one row: column index")
CALL OK(ALL(iao(1:2) .EQ. [1, 2]), &
        "one row: row starts")

END PROGRAM main
