!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to a block sparse row matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToBSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), ao(4, 2)
INTEGER(I4B) :: ja(7), ia(5), jao(2), iao(3), iw(2), ierr

! The matrix in the tests is
!   | 1 2 | 0 0 |
!   | 3 0 | 0 0 |
!   |-----|-----|
!   | 0 0 | 5 6 |
!   | 0 0 | 7 8 |
a = [1.0_DFP, 2.0_DFP, 3.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP, 8.0_DFP]
ja = [1, 2, 1, 3, 4, 3, 4]
ia = [1, 3, 4, 6, 8]

! Test 1: job = -1 finds the number of blocks
CALL CSRToBSR(-1, 4, 2, 4, a, ja, ia, ao, jao, iao, iw, ierr)
CALL OK(ierr .EQ. 0 .AND. iao(1) .EQ. 2, "number of blocks")

! Test 2: convert the matrix. Each block is stored column by column.
CALL CSRToBSR(1, 4, 2, 4, a, ja, ia, ao, jao, iao, iw, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(jao .EQ. [1, 2]), &
        "block column indices")
CALL OK(ALL(iao .EQ. [1, 2, 3]), &
        "block row starts")
CALL OK(ALL(ABS(ao(:, 1) - [1.0_DFP, 3.0_DFP, 2.0_DFP, 0.0_DFP]) .LT. tol), &
        "block 1 is filled with a zero")
CALL OK(ALL(ABS(ao(:, 2) - [5.0_DFP, 7.0_DFP, 6.0_DFP, 8.0_DFP]) .LT. tol), &
        "block 2")

! Test 3: a block has 4 elements, but `na` is 3
CALL CSRToBSR(1, 4, 2, 3, a, ja, ia, ao, jao, iao, iw, ierr)
CALL OK(ierr .EQ. 2, "first dimension too small")

END PROGRAM main
