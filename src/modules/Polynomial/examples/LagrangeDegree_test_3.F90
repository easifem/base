!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: LagrangeDegree for prisms, pyramids and unknown element types
!
! Pyramids and unknown element types give a defined empty table.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Pyramid
USE LagrangePolynomialUtility, ONLY: LagrangeDegree
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an order 1 prism has 6 monomials
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=1_I4B, elemType=Prism)
  CALL OK(ALL(SHAPE(degree) .EQ. [6, 3]), "Prism: shape is (6, 3)")
  CALL OK(ALL(degree(4, :) .EQ. [0, 0, 1]), "Prism: row 4 is z")
  CALL OK(ALL(degree(6, :) .EQ. [0, 1, 1]), "Prism: row 6 is y z")
END BLOCK

! Test 2: pyramid gives an allocated 0 by 3 table
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=2_I4B, elemType=Pyramid)
  CALL OK(ALLOCATED(degree), "Pyramid: table is allocated")
  CALL OK(ALL(SHAPE(degree) .EQ. [0, 3]), "Pyramid: shape is (0, 3)")
END BLOCK

! Test 3: unknown element type gives an allocated 0 by 0 table
BLOCK
  INTEGER(I4B), ALLOCATABLE :: degree(:, :)
  degree = LagrangeDegree(order=1_I4B, elemType=-100_I4B)
  CALL OK(ALLOCATED(degree), "unknown type: table is allocated")
  CALL OK(ALL(SHAPE(degree) .EQ. [0, 0]), "unknown type: shape is (0, 0)")
END BLOCK

END PROGRAM main
