!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a diagonal matrix format to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: DIAToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! The matrix in the tests is
!   | 1 0 0 |
!   | 0 2 4 |
!   | 0 0 3 |
REAL(DFP) :: diag(3, 2), a(6)
INTEGER(I4B) :: ioff(2), ja(6), ia(4)

! The second diagonal is above the main diagonal, with elements 0 and 4.
! The value 99 is outside the matrix.
ioff = [0, 1]
diag(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
diag(:, 2) = [0.0_DFP, 4.0_DFP, 99.0_DFP]

! Test 1: job = 0 drops the zero
CALL DIAToCSR(3, 0, 2, diag, 3, ioff, a, ja, ia)
CALL OK(ALL(ia .EQ. [1, 2, 4, 5]), &
        "without zeros: row starts")
CALL OK(ALL(ABS(a(1:4) - [1.0_DFP, 2.0_DFP, 4.0_DFP, 3.0_DFP]) .LT. tol), &
        "without zeros: values")
CALL OK(ALL(ja(1:4) .EQ. [1, 2, 3, 3]), &
        "without zeros: column indices")

! Test 2: job = 1 keeps the zero
CALL DIAToCSR(3, 1, 2, diag, 3, ioff, a, ja, ia)
CALL OK(ALL(ia .EQ. [1, 3, 5, 6]), &
        "with zeros: row starts")
CALL OK(ALL(ABS(a(1:5) - &
            [1.0_DFP, 0.0_DFP, 2.0_DFP, 4.0_DFP, 3.0_DFP]) .LT. tol), &
        "with zeros: values")
CALL OK(ALL(ja(1:5) .EQ. [1, 2, 2, 3, 3]), &
        "with zeros: column indices")

END PROGRAM main
