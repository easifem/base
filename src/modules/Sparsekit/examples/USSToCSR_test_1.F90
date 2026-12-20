!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert an unsymmetric sparse skyline matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: USSToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), diag(3), al(2), au(2)
INTEGER(I4B) :: ja(7), ia(4), jal(2), ial(4), jau(2), iau(4)

! The lower triangle is stored by rows, and the upper one by columns.
! The matrix is
!   | 2 1 8 |
!   | 3 4 0 |
!   | 0 6 7 |
diag = [2.0_DFP, 4.0_DFP, 7.0_DFP]
al = [3.0_DFP, 6.0_DFP]
jal = [1, 2]
ial = [1, 1, 2, 3]
au = [1.0_DFP, 8.0_DFP]
jau = [1, 1]
iau = [1, 1, 2, 3]

! Test 1: convert the matrix
CALL USSToCSR(3, a, ja, ia, diag, al, jal, ial, au, jau, iau)
CALL OK(ALL(ABS(a - &
            [2.0_DFP, 1.0_DFP, 8.0_DFP, 3.0_DFP, 4.0_DFP, 6.0_DFP, &
              7.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ja .EQ. [1, 2, 3, 1, 2, 2, 3]), &
        "column indices")
CALL OK(ALL(ia .EQ. [1, 4, 6, 8]), &
        "row starts")

! Test 2: the result also contains a zero on the diagonal
diag(2) = 0.0_DFP
CALL USSToCSR(3, a, ja, ia, diag, al, jal, ial, au, jau, iau)
CALL OK(ALL(ABS(a - &
            [2.0_DFP, 1.0_DFP, 8.0_DFP, 3.0_DFP, 0.0_DFP, 6.0_DFP, &
              7.0_DFP]) .LT. tol), &
        "zero on the diagonal")

END PROGRAM main
