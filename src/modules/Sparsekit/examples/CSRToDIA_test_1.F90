!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract diagonals from a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToDIA
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
REAL(DFP) :: a(5), diag(3, 5), ao(5)
INTEGER(I4B) :: ja(5), ia(4), ioff(5), jao(5), iao(4), ind(5), idiag

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: job = 0 extracts the diagonals given in `ioff`
idiag = 3
ioff(1:3) = [0, 2, -2]
CALL CSRToDIA(3, idiag, 0, a, ja, ia, 3, diag, ioff, ao, jao, iao, ind)
CALL OK(ALL(ABS(diag(:, 1) - [2.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
        "main diagonal")
CALL OK(ALL(ABS(diag(:, 2) - [1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
        "diagonal with offset 2")
CALL OK(ALL(ABS(diag(:, 3) - [0.0_DFP, 0.0_DFP, 4.0_DFP]) .LT. tol), &
        "diagonal with offset -2")

! Test 2: job = 11 selects the longest diagonal, and stores the rest as CSR
idiag = 1
CALL CSRToDIA(3, idiag, 11, a, ja, ia, 3, diag, ioff, ao, jao, iao, ind)
CALL OK(idiag .EQ. 1 .AND. ioff(1) .EQ. 0, "selects the main diagonal")
CALL OK(ALL(ABS(diag(:, 1) - [2.0_DFP, 3.0_DFP, 5.0_DFP]) .LT. tol), &
        "selected diagonal")
CALL OK(ALL(ABS(ao(1:2) - [1.0_DFP, 4.0_DFP]) .LT. tol), &
        "other elements: values")
CALL OK(ALL(jao(1:2) .EQ. [3, 1]), &
        "other elements: column indices")
CALL OK(ALL(iao .EQ. [1, 2, 2, 3]), &
        "other elements: row starts")

! Test 3: the caller asks for 5 diagonals, but the matrix has 3
idiag = 5
CALL CSRToDIA(3, idiag, 10, a, ja, ia, 3, diag, ioff, ao, jao, iao, ind)
CALL OK(idiag .EQ. 3, "number of diagonals found")
CALL OK(ALL(ioff(1:3) .EQ. [0, -2, 2]), &
        "longest diagonal first")

END PROGRAM main
