!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Convert a coordinate matrix to a CSR matrix in place

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: COOToCSRInPlace
USE Sparsekit, ONLY: CSRToDense
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), dns(3, 3)
INTEGER(I4B) :: ja(5), ia(5), iwk(4), ierr

! Test 1: `ia` holds row indices before the call, and row starts after it
a = [5.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 1.0_DFP]
ia = [3, 2, 1, 3, 1]
ja = [3, 2, 1, 1, 3]
CALL COOToCSRInPlace(3, 5, 1, a, ja, ia, iwk)
CALL OK(ALL(ia(1:4) .EQ. [1, 3, 4, 6]), &
        "row starts")

! The columns are not sorted, so compare the dense matrix
CALL CSRToDense(3, 3, a, ja, ia, dns, 3, ierr)
CALL OK(ALL(ABS(dns(1, :) - [2.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
        "row 1")
CALL OK(ALL(ABS(dns(2, :) - [0.0_DFP, 3.0_DFP, 0.0_DFP]) .LT. tol), &
        "row 2")
CALL OK(ALL(ABS(dns(3, :) - [4.0_DFP, 0.0_DFP, 5.0_DFP]) .LT. tol), &
        "row 3")

! Test 2: with job = 0 the routine does not change the values
a = [5.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 1.0_DFP]
ia = [3, 2, 1, 3, 1]
ja = [3, 2, 1, 1, 3]
CALL COOToCSRInPlace(3, 5, 0, a, ja, ia, iwk)
CALL OK(ALL(ia(1:4) .EQ. [1, 3, 4, 6]), &
        "only the pattern: row starts")
CALL OK(ALL(ABS(a - &
            [5.0_DFP, 3.0_DFP, 2.0_DFP, 4.0_DFP, 1.0_DFP]) .LT. tol), &
        "only the pattern: values stay the same")

END PROGRAM main
