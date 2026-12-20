!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a CSR matrix to a dense matrix

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRToDense
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), dns(3, 3)
INTEGER(I4B) :: ja(5), ia(4), ierr

a = [2.0_DFP, 1.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
ja = [1, 3, 2, 1, 3]
ia = [1, 3, 4, 6]

! Test 1: the routine also sets the zeros
CALL CSRToDense(3, 3, a, ja, ia, dns, 3, ierr)
CALL OK(ierr .EQ. 0, "success")
CALL OK(ALL(ABS(dns(1, :) - [2.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
        "row 1")
CALL OK(ALL(ABS(dns(2, :) - [0.0_DFP, 3.0_DFP, 0.0_DFP]) .LT. tol), &
        "row 2")
CALL OK(ALL(ABS(dns(3, :) - [4.0_DFP, 0.0_DFP, 5.0_DFP]) .LT. tol), &
        "row 3")

! Test 2: with ncol = 2 the element in row 1 and column 3 does not fit
CALL CSRToDense(3, 2, a, ja, ia, dns, 3, ierr)
CALL OK(ierr .EQ. 1, "column index too large: stops in row 1")

END PROGRAM main
