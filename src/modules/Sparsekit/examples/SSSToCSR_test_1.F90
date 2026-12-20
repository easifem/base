!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a symmetric sparse skyline matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: SSSToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), diag(3), al(2), au(2)
INTEGER(I4B) :: ja(7), ia(4), jal(2), ial(4)

! The matrix is
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
! au(k) is the mirror of al(k)
diag = [2.0_DFP, 4.0_DFP, 7.0_DFP]
al = [3.0_DFP, 6.0_DFP]
au = [1.0_DFP, 5.0_DFP]
jal = [1, 2]
ial = [1, 1, 2, 3]
CALL SSSToCSR(3, a, ja, ia, diag, al, jal, ial, au)

CALL OK(ALL(ABS(a - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, &
              7.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ja .EQ. [1, 2, 1, 2, 3, 2, 3]), &
        "column indices")
CALL OK(ALL(ia .EQ. [1, 3, 6, 8]), &
        "row starts")

END PROGRAM main
