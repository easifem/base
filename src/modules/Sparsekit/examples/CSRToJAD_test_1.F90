!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to jagged diagonal format

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToJAD
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), iperm(3), jao(5), iao(3), idiag

! The matrix is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]
CALL CSRToJAD(3, a, ja, ia, idiag, iperm, ao, jao, iao)

CALL OK(idiag .EQ. 2, "number of jagged diagonals")
! Rows 1 and 3 have two elements, and row 2 has one
CALL OK(ALL(iperm .EQ. [1, 3, 2]), &
        "longest rows first")
CALL OK(ALL(iao .EQ. [1, 4, 6]), &
        "start of each jagged diagonal")
CALL OK(ALL(ABS(ao(1:3) - [2.0_DFP, 4.0_DFP, 3.0_DFP]) .LT. tol), &
        "first jagged diagonal: values")
CALL OK(ALL(jao(1:3) .EQ. [1, 1, 2]), &
        "first jagged diagonal: column indices")
CALL OK(ALL(ABS(ao(4:5) - [1.0_DFP, 5.0_DFP]) .LT. tol), &
        "second jagged diagonal: values")
CALL OK(ALL(jao(4:5) .EQ. [3, 3]), &
        "second jagged diagonal: column indices")

END PROGRAM main
