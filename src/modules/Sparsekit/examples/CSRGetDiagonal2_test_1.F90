!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Extract a diagonal from a read-only CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetDiagonal2
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in tests 1 to 4 is a constant, so nothing can change it:
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
REAL(DFP), PARAMETER :: a(7) = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, &
                                5.0_DFP, 6.0_DFP, 7.0_DFP]
INTEGER(I4B), PARAMETER :: ja(7) = [1, 2, 1, 2, 3, 2, 3]
INTEGER(I4B), PARAMETER :: ia(4) = [1, 3, 6, 8]
! The matrix in tests 5 and 6 has an empty row and unsorted columns:
!   | 0 8 0 9 |
!   | 0 0 0 0 |
REAL(DFP), PARAMETER :: b(2) = [9.0_DFP, 8.0_DFP]
INTEGER(I4B), PARAMETER :: jb(2) = [4, 2]
INTEGER(I4B), PARAMETER :: ib(3) = [1, 3, 3]
REAL(DFP) :: diag(3)
INTEGER(I4B) :: idiag(3), nlen

! Test 1: main diagonal
CALL CSRGetDiagonal2(3, 3, a, ja, ia, nlen, diag, idiag, 0)
CALL OK(nlen .EQ. 3, "main diagonal: number of elements")
CALL OK(ALL(ABS(diag - [2.0_DFP, 4.0_DFP, 7.0_DFP]) .LT. tol), &
        "main diagonal: values")
CALL OK(ALL(idiag .EQ. [1, 4, 7]), "main diagonal: positions")

! Test 2: ioff = 1 is the diagonal above it. It has no element in row 3.
CALL CSRGetDiagonal2(3, 3, a, ja, ia, nlen, diag, idiag, 1)
CALL OK(nlen .EQ. 2, "upper diagonal: number of elements")
CALL OK(ALL(ABS(diag - [1.0_DFP, 5.0_DFP, 0.0_DFP]) .LT. tol), &
        "upper diagonal: values")
CALL OK(ALL(idiag .EQ. [2, 5, 0]), "upper diagonal: positions")

! Test 3: ioff = -1 is the diagonal below it. It has no element in row 1.
CALL CSRGetDiagonal2(3, 3, a, ja, ia, nlen, diag, idiag, -1)
CALL OK(nlen .EQ. 2, "lower diagonal: number of elements")
CALL OK(ALL(ABS(diag - [0.0_DFP, 3.0_DFP, 6.0_DFP]) .LT. tol), &
        "lower diagonal: values")
CALL OK(ALL(idiag .EQ. [0, 3, 6]), "lower diagonal: positions")

! Test 4: a diagonal outside of the matrix
CALL CSRGetDiagonal2(3, 3, a, ja, ia, nlen, diag, idiag, 3)
CALL OK(nlen .EQ. 0, "outside: number of elements")
CALL OK(ALL(ABS(diag) .LT. tol), "outside: values")
CALL OK(ALL(idiag .EQ. 0), "outside: positions")

! Test 5: rectangular matrix, diagonal with one element
CALL CSRGetDiagonal2(2, 4, b, jb, ib, nlen, diag, idiag, 1)
CALL OK(nlen .EQ. 1, "rectangular: number of elements")
CALL OK(ALL(ABS(diag(1:2) - [8.0_DFP, 0.0_DFP]) .LT. tol), &
        "rectangular: values")
CALL OK(ALL(idiag(1:2) .EQ. [2, 0]), "rectangular: positions")

! Test 6: rectangular matrix, the last column
CALL CSRGetDiagonal2(2, 4, b, jb, ib, nlen, diag, idiag, 3)
CALL OK(nlen .EQ. 1, "last column: number of elements")
CALL OK(ALL(ABS(diag(1:2) - [9.0_DFP, 0.0_DFP]) .LT. tol), &
        "last column: values")
CALL OK(ALL(idiag(1:2) .EQ. [1, 0]), "last column: positions")

END PROGRAM main
