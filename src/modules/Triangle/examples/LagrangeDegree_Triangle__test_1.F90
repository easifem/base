!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing LagrangeDegree_Triangle_

PROGRAM main
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE TriangleInterpolationUtility, ONLY: LagrangeDegree_Triangle_
IMPLICIT NONE

INTEGER(I4B) :: ans(8, 2), nrow, ncol

ans = -1
CALL LagrangeDegree_Triangle_(order=2_I4B, ans=ans, nrow=nrow, ncol=ncol)

! Test 1: the six monomials of order 2
CALL OK(nrow .EQ. 6 .AND. ncol .EQ. 2, "order 2: size")
CALL OK(ALL(ans(1:6, 1) .EQ. [0, 1, 2, 0, 1, 0]), "order 2: degrees of x")
CALL OK(ALL(ans(1:6, 2) .EQ. [0, 0, 0, 1, 1, 2]), "order 2: degrees of y")

! Test 2: the other rows do not change
CALL OK(ALL(ans(7:8, :) .EQ. -1), "order 2: other rows do not change")

END PROGRAM main
