!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a dense matrix to a CSR matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: DenseToCSR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), dns(3, 3)
INTEGER(I4B) :: ja(5), ia(4), ierr

dns(1, :) = [2.0_DFP, 0.0_DFP, 1.0_DFP]
dns(2, :) = [0.0_DFP, 3.0_DFP, 0.0_DFP]
dns(3, :) = [4.0_DFP, 0.0_DFP, 5.0_DFP]

! Test 1: the routine drops the zeros
CALL DenseToCSR(3, 3, 5, dns, 3, a, ja, ia, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(a - &
            [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]) .LT. tol), &
        "values")
CALL OK(ALL(ja .EQ. [1, 3, 2, 1, 3]), &
        "column indices")
CALL OK(ALL(ia .EQ. [1, 3, 4, 6]), &
        "row starts")

! Test 2: there is room for two elements only, so row 2 does not fit
CALL DenseToCSR(3, 3, 2, dns, 3, a, ja, ia, ierr)
CALL OK(ierr .EQ. 2, "arrays too small: stops in row 2")

END PROGRAM main
