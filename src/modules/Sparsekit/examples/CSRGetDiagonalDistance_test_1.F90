!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Compute the average distance from the diagonal

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetDiagonalDistance
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
! | x x 0 |
! | x x x |
! | 0 0 x |
REAL(DFP) :: dist, std
INTEGER(I4B) :: ja(6), ia(4)

ja = [1, 2, 1, 2, 3, 3]
ia = [1, 3, 6, 7]

! Test 1: three elements have the distance 0, and three the distance 1
CALL CSRGetDiagonalDistance(3, 6, ja, ia, dist, std)
CALL OK(ABS(dist - 0.5_DFP) .LT. tol, "average distance")
CALL OK(ABS(std - 0.5_DFP) .LT. tol, "standard deviation")

! Test 2: a matrix without elements
ia = 1
CALL CSRGetDiagonalDistance(3, 0, ja, ia, dist, std)
CALL OK(ABS(dist) + ABS(std) .LT. tol, "no elements: zero")

END PROGRAM main
