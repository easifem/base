!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing LagrangeDegree_Hexahedron, exponents of the monomials
! of a Lagrange space on a hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: LagrangeDegree_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 1, x exponent varies fastest, then y, then z
BLOCK
  INTEGER(I4B), ALLOCATABLE :: d(:, :)

  d = LagrangeDegree_Hexahedron(order=1_I4B)
  CALL OK(ALL(SHAPE(d) .EQ. [8, 3]), "order 1: shape is (8, 3)")
  CALL OK(ALL(d(1, :) .EQ. [0, 0, 0]), "order 1: row 1 is 1")
  CALL OK(ALL(d(2, :) .EQ. [1, 0, 0]), "order 1: row 2 is x")
  CALL OK(ALL(d(3, :) .EQ. [0, 1, 0]), "order 1: row 3 is y")
  CALL OK(ALL(d(5, :) .EQ. [0, 0, 1]), "order 1: row 5 is z")
  CALL OK(ALL(d(8, :) .EQ. [1, 1, 1]), "order 1: row 8 is xyz")
END BLOCK

! Test 2: orders p=2, q=1, r=1
BLOCK
  INTEGER(I4B), ALLOCATABLE :: d(:, :)

  d = LagrangeDegree_Hexahedron(p=2_I4B, q=1_I4B, r=1_I4B)
  CALL OK(ALL(SHAPE(d) .EQ. [12, 3]), "p=2,q=1,r=1: shape is (12, 3)")
  CALL OK(ALL(d(3, :) .EQ. [2, 0, 0]), "p=2,q=1,r=1: row 3 is x**2")
  CALL OK(ALL(d(4, :) .EQ. [0, 1, 0]), "p=2,q=1,r=1: row 4 is y")
  CALL OK(ALL(d(12, :) .EQ. [2, 1, 1]), &
          "p=2,q=1,r=1: row 12 is x**2 y z")
END BLOCK

END PROGRAM main
