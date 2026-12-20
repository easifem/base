!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Transpose a square CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToCSC
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), jao(5), iao(4)

! The matrix and its transpose are
!   | 2 0 1 |    | 2 0 4 |
!   | 0 3 0 |    | 0 3 0 |
!   | 4 0 5 |    | 1 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: job = 1 also computes the values
CALL CSRToCSC(3, 1, 1, a, ja, ia, ao, jao, iao)
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 4.0_DFP, 3.0_DFP, 1.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 3, 2, 1, 3]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 4, 6]), &
        "row starts")

! Test 2: job = 0 computes only the pattern
ao = 0.0_DFP
jao = 0
CALL CSRToCSC(3, 0, 1, a, ja, ia, ao, jao, iao)
CALL OK(ALL(jao .EQ. [1, 3, 2, 1, 3]), &
        "only the pattern: column indices")
CALL OK(ALL(ABS(ao) .LT. tol), "only the pattern: values stay the same")

END PROGRAM main
