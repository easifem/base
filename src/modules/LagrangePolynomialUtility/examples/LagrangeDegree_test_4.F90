!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeDegree gives one constant monomial for a point, so the
! table size agrees with LagrangeDOF

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a point gives a 1 by 1 table with exponent 0
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=0_I4B, elemType=Point)
  CALL OK(ALL(SHAPE(degree) .EQ. [1, 1]), "Point: shape is (1, 1)")
  CALL OK(ALL(degree .EQ. 0), "Point: exponent is 0")
END BLOCK

! Test 2: the number of rows equals LagrangeDOF
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=1_I4B, elemType=Point)
  CALL OK(SIZE(degree, 1) .EQ. LagrangeDOF(order=1_I4B, elemType=Point), &
          "Point: rows equal LagrangeDOF")
END BLOCK

END PROGRAM main
