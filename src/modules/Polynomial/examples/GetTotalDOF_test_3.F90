!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: GetTotalDOF gives one DOF for a Point element

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point
USE InterpolationUtility, ONLY: GetTotalDOF
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a point carries one DOF
BLOCK
  INTEGER(I4B) :: n
  n = GetTotalDOF(elemType=Point, order=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange")
  CALL OK(n .EQ. 1_I4B, "Point has one DOF")
END BLOCK

! Test 2: same count as LagrangeDOF for a point
BLOCK
  INTEGER(I4B) :: n, m
  n = GetTotalDOF(elemType=Point, order=1_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange")
  m = LagrangeDOF(order=1_I4B, elemType=Point)
  CALL OK(n .EQ. m, "same as LagrangeDOF for Point")
END BLOCK

END PROGRAM main
