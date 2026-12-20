!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a block sparse row matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: BSRToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(4, 2), ao(8)
INTEGER(I4B) :: ja(2), ia(3), jao(8), iao(5)

! The matrix has two blocks of size 2 x 2
!   | 1 2 | 0 0 |
!   | 3 4 | 0 0 |
!   |-----|-----|
!   | 0 0 | 5 6 |
!   | 0 0 | 7 8 |
! Each block is stored column by column
a(:, 1) = [1.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP]
a(:, 2) = [5.0_DFP, 7.0_DFP, 6.0_DFP, 8.0_DFP]
ja = [1, 2]
ia = [1, 2, 3]

! Test 1: job = 1 also copies the values
CALL BSRToCSR(1, 2, 2, 4, a, ja, ia, ao, jao, iao)
CALL OK(ALL(ABS(ao - &
            [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP, &
              8.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jao .EQ. [1, 2, 1, 2, 3, 4, 3, 4]), &
        "column indices")
CALL OK(ALL(iao .EQ. [1, 3, 5, 7, 9]), &
        "row starts")

! Test 2: job = 0 finds only the pattern
ao = 0.0_DFP
jao = 0
CALL BSRToCSR(0, 2, 2, 4, a, ja, ia, ao, jao, iao)
CALL OK(ALL(jao .EQ. [1, 2, 1, 2, 3, 4, 3, 4]), &
        "only the pattern: column indices")
CALL OK(ALL(ABS(ao) .LT. tol), "only the pattern: values stay the same")

END PROGRAM main
