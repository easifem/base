!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: LagrangeDegree_Pyramid returns an empty table
!
! The Lagrange functions of a pyramid are not polynomials, so they have no
! table of monomial degrees.

PROGRAM main
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: I4B
USE PyramidInterpolationUtility, ONLY: LagrangeDegree_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), ALLOCATABLE :: ans(:, :)
INTEGER(I4B) :: order
LOGICAL :: isok

DO order = 0, 3
  ans = LagrangeDegree_Pyramid(order=order)
  isok = ALLOCATED(ans)
  IF (isok) isok = ALL(SHAPE(ans) .EQ. [0, 3])
  CALL OK(isok, "order "//ToString(order)//": shape is (0, 3)")
END DO

END PROGRAM main
