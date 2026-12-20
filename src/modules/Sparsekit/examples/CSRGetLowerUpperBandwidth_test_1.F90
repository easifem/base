!> author: Vikas Sharma, Ph. D.
! date: 2026-12-20
! summary: Find the lower and upper bandwidth

PROGRAM main
USE GlobalData, ONLY: I4B
USE Sparsekit, ONLY: CSRGetLowerUpperBandwidth
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ja(7), ia(4), ml, mu

! Test 1: tridiagonal matrix
ja = [1, 2, 1, 2, 3, 2, 3]
ia = [1, 3, 6, 8]
CALL CSRGetLowerUpperBandwidth(3, ja, ia, ml, mu)
CALL OK(ml .EQ. 1 .AND. mu .EQ. 1, "tridiagonal matrix")

! Test 2: only A(1, 3) and A(2, 3) are not zero. All elements are above the
! main diagonal, so the lower bandwidth is negative.
ja(1:2) = [3, 3]
ia = [1, 2, 3, 3]
CALL CSRGetLowerUpperBandwidth(3, ja, ia, ml, mu)
CALL OK(ml .EQ. -1 .AND. mu .EQ. 2, "elements only above the diagonal")

! Test 3: matrix without elements
ia = 1
CALL CSRGetLowerUpperBandwidth(3, ja, ia, ml, mu)
CALL OK(ml .EQ. -3 .AND. mu .EQ. -3, "matrix without elements")

END PROGRAM main
