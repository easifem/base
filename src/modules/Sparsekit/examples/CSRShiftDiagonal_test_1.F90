!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Add a scalar to the diagonal of a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRShiftDiagonal
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! A = | 1 2 |
!     | 5 0 |
! The arrays have room for the missing diagonal element of row 2
REAL(DFP) :: a(4)
INTEGER(I4B) :: ja(4), ia(3), iw(2)

a = [1.0_DFP, 2.0_DFP, 5.0_DFP, 0.0_DFP]
ja = [1, 2, 1, 0]
ia = [1, 3, 4]

! Test 1: A + 10*I = | 11  2 |
!                    |  5 10 |
! The routine inserts the diagonal element of row 2
CALL CSRShiftDiagonal(2, a, ja, ia, 10.0_DFP, iw)
CALL OK(ALL(ABS(a - [11.0_DFP, 2.0_DFP, 5.0_DFP, 10.0_DFP]) .LT. tol), &
        "insertion: values")
CALL OK(ALL(ja .EQ. [1, 2, 1, 2]), &
        "insertion: column indices")
CALL OK(ALL(ia .EQ. [1, 3, 5]), &
        "insertion: row starts")
CALL OK(ALL(iw .EQ. [1, 4]), &
        "insertion: positions of the diagonal")

! Test 2: now the diagonal is complete. Subtract the same value.
CALL CSRShiftDiagonal(2, a, ja, ia, -10.0_DFP, iw)
CALL OK(ALL(ABS(a - [1.0_DFP, 2.0_DFP, 5.0_DFP, 0.0_DFP]) .LT. tol), &
        "complete diagonal: values")
CALL OK(ALL(ia .EQ. [1, 3, 5]), &
        "complete diagonal: the structure stays the same")

END PROGRAM main
