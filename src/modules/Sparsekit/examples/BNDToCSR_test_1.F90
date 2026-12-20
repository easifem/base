!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a LINPACK banded matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: BNDToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(7), abd(3, 3)
INTEGER(I4B) :: ja(7), ia(4), ierr

! The matrix in the tests is
!   | 2 1 0 |
!   | 3 4 5 |
!   | 0 6 7 |
abd(1, :) = [0.0_DFP, 1.0_DFP, 5.0_DFP]
abd(2, :) = [2.0_DFP, 4.0_DFP, 7.0_DFP]
abd(3, :) = [3.0_DFP, 6.0_DFP, 0.0_DFP]

! Test 1: one diagonal below and one above the main diagonal
CALL BNDToCSR(3, abd, 3, 3, 1, 1, a, ja, ia, 7, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(a - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP, 6.0_DFP, &
              7.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ja .EQ. [1, 2, 1, 2, 3, 2, 3]), &
        "column indices")
CALL OK(ALL(ia .EQ. [1, 3, 6, 8]), &
        "row starts")

! Test 2: there is room for two elements only
CALL BNDToCSR(3, abd, 3, 3, 1, 1, a, ja, ia, 2, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

END PROGRAM main
