!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Split the strict lower triangle by diagonal blocks

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRSplitBlockDiagonal
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(8), bdiag(2), ao(2)
INTEGER(I4B) :: ja(8), ia(5), jao(2), iao(5)

! The matrix is divided into blocks of size 2
!   | 9 0 | 0 0 |
!   | 1 9 | 0 0 |
!   |-----|-----|
!   | 2 0 | 9 0 |
!   | 0 3 | 4 9 |
a = [9.0_DFP, 1.0_DFP, 9.0_DFP, 2.0_DFP, 9.0_DFP, 3.0_DFP, 4.0_DFP, 9.0_DFP]
ja = [1, 1, 2, 1, 3, 2, 3, 4]
ia = [1, 2, 4, 6, 9]
CALL CSRSplitBlockDiagonal(4, a, ja, ia, bdiag, 2, ao, jao, iao)

! The routine ignores the diagonal elements
CALL OK(ALL(ABS(bdiag - [1.0_DFP, 4.0_DFP]) .LT. tol), &
        "elements inside the diagonal blocks")
CALL OK(ALL(ABS(ao - [2.0_DFP, 3.0_DFP]) .LT. tol), &
        "other elements: values")
CALL OK(ALL(jao .EQ. [1, 2]), &
        "other elements: column indices")
CALL OK(ALL(iao .EQ. [1, 1, 1, 2, 3]), &
        "other elements: row starts")

END PROGRAM main
