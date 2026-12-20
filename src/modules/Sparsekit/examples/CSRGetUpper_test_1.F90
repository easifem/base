!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract the upper triangle of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetUpper
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in the tests is
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
REAL(DFP) :: a(7), ao(5)
INTEGER(I4B) :: ja(7), ia(4), jao(5), iao(4)

ia = [1, 3, 6, 8]

! Test 1: columns in increasing order
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 1, 2, 3, 2, 3]
CALL CSRGetUpper(3, a, ja, ia, ao, jao, iao)
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 4.0_DFP, 5.0_DFP, 7.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 2, 2, 3, 3]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 5, 6]), &
        "row starts")

! Test 2: row 2 has the columns 3, 2, 1. The diagonal becomes the first one.
a = [2.0_DFP, 1.0_DFP, 5.0_DFP, 4.0_DFP, 3.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 3, 2, 1, 2, 3]
CALL CSRGetUpper(3, a, ja, ia, ao, jao, iao)
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 4.0_DFP, 5.0_DFP, 7.0_DFP]) .LT. tol), &
        "not sorted: values")
CALL OK(ALL(jao .EQ. [1, 2, 2, 3, 3]), &
        "not sorted: column indices")

END PROGRAM main
