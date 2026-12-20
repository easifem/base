!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a jagged diagonal matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: JADToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(3), iperm(3), jao(5), iao(4)

! The rows are stored in the order 1, 3, 2. The matrix is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
iperm = [1, 3, 2]
a = [2.0_DFP, 4.0_DFP, 3.0_DFP, 1.0_DFP, 5.0_DFP]
ja = [1, 1, 2, 3, 3]
ia = [1, 4, 6]
CALL JADToCSR(3, 2, a, ja, ia, iperm, ao, jao, iao)

! The result has the original order of the rows
CALL OK(ALL(ABS(ao - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 3, 2, 1, 3]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 4, 6]), &
        "row starts")

END PROGRAM main
