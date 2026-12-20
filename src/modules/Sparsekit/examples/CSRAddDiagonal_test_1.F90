!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add a diagonal matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRAddDiagonal
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 2 |
!     | 5 0 |
! The arrays have room for the missing diagonal element of row 2
REAL(DFP) :: a(4), b(4), diag(2)
INTEGER(I4B) :: ja(4), ia(3), jb(4), ib(3), iw(2)

a = [1.0_DFP, 2.0_DFP, 5.0_DFP, 0.0_DFP]
ja = [1, 2, 1, 0]
ia = [1, 3, 4]
diag = [10.0_DFP, 20.0_DFP]

! Test 1: B = | 11  2 |
!             |  5 20 |
! The routine inserts the diagonal element of row 2
CALL CSRAddDiagonal(2, 1, a, ja, ia, diag, b, jb, ib, iw)
CALL OK(ALL(ABS(b - [11.0_DFP, 2.0_DFP, 5.0_DFP, 20.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(jb .EQ. [1, 2, 1, 2]), &
        "column indices")
CALL OK(ALL(ib .EQ. [1, 3, 5]), &
        "row starts")
CALL OK(ALL(iw .EQ. [1, 4]), &
        "positions of the diagonal")

! Test 2: in place, with job = 0
CALL CSRAddDiagonal(2, 0, a, ja, ia, diag, a, ja, ia, iw)
CALL OK(ALL(ABS(a - [11.0_DFP, 2.0_DFP, 5.0_DFP, 20.0_DFP]) .LT. tol), &
        "in place: values")
CALL OK(ALL(ja .EQ. [1, 2, 1, 2]), &
        "in place: column indices")
CALL OK(ALL(ia .EQ. [1, 3, 5]), &
        "in place: row starts")

END PROGRAM main
