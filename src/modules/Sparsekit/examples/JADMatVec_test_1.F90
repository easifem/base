!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Product of a JAD matrix and a vector

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: JADMatVec
USE Sparsekit, ONLY: PermuteRealVector
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: a(5), x(n), y(n)
INTEGER(I4B) :: ja(5), ia(3), iperm(n)

! The matrix in the tests is
!   | 2 0 1 |
!   | 0 3 0 |
!   | 4 0 5 |
! The rows in sorted order are 1, 3 and 2.

! The first jagged diagonal has the first element of each row
a = [2.0_DFP, 4.0_DFP, 3.0_DFP, 1.0_DFP, 5.0_DFP]
ja = [1, 1, 2, 3, 3]
ia = [1, 4, 6]
iperm = [1, 3, 2]
x = [1.0_DFP, 2.0_DFP, 3.0_DFP]

! Test 1: the result is in the sorted row order
CALL JADMatVec(n, x, y, 2, a, ja, ia)
CALL OK(ALL(ABS(y - [5.0_DFP, 19.0_DFP, 6.0_DFP]) .LT. tol), &
        "sorted row order")

! Test 2: PermuteRealVector restores the original order
CALL PermuteRealVector(n, y, iperm)
CALL OK(ALL(ABS(y - [5.0_DFP, 6.0_DFP, 19.0_DFP]) .LT. tol), &
        "original row order")

END PROGRAM main
