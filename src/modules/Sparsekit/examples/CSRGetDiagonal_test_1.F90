!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract a diagonal from a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetDiagonal
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in the tests is
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
REAL(DFP) :: a(7), diag(3)
INTEGER(I4B) :: ja(7), ia(4), idiag(3), nlen

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, 7.0_DFP]
ja = [1, 2, 1, 2, 3, 2, 3]
ia = [1, 3, 6, 8]

! Test 1: main diagonal
CALL CSRGetDiagonal(3, 3, 0, a, ja, ia, nlen, diag, idiag, 0)
CALL OK(nlen .EQ. 3, "main diagonal: number of elements")
CALL OK(ALL(ABS(diag - [2.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
        "main diagonal: values")
CALL OK(ALL(idiag .EQ. [1, 4, 7]), &
        "main diagonal: positions")

! Test 2: ioff = 1 is the diagonal above it. It has no element in row 3.
CALL CSRGetDiagonal(3, 3, 0, a, ja, ia, nlen, diag, idiag, 1)
CALL OK(nlen .EQ. 2, "upper diagonal: number of elements")
CALL OK(ALL(ABS(diag - [1.0_DFP, 5.0_DFP, 0.0_DFP]) .LT. tol), &
        "upper diagonal: values")
CALL OK(ALL(idiag .EQ. [2, 5, 0]), &
        "upper diagonal: positions")

! Test 3: job = 1 also removes the main diagonal from the matrix
CALL CSRGetDiagonal(3, 3, 1, a, ja, ia, nlen, diag, idiag, 0)
CALL OK(ALL(ABS(diag - [2.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
        "removed diagonal")
CALL OK(ALL(ABS(a(1:4) - [1.0_DFP, 3.0_DFP, 5.0_DFP, 6.0_DFP]) .LT. tol), &
        "other elements: values")
CALL OK(ALL(ja(1:4) .EQ. [2, 1, 3, 2]), &
        "other elements: column indices")
CALL OK(ALL(ia .EQ. [1, 2, 4, 5]), &
        "other elements: row starts")

END PROGRAM main
