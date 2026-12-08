!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing EdgeConnectivity_Hexahedron, local vertices of the 12
! edges

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: EdgeConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the 12 edges of the reference hexahedron
! Column iedge holds the start and end vertex of edge iedge
BLOCK
  INTEGER(I4B) :: con(2, 12), expected(2, 12)

  expected = RESHAPE([1, 2, 1, 4, 1, 5, 2, 3, 2, 6, 3, 4, &
                      3, 7, 4, 8, 5, 6, 5, 8, 6, 7, 7, 8], [2, 12])
  con = EdgeConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                    baseContinuity="H1")
  CALL OK(ALL(con .EQ. expected), "Lagrange H1: 12 edges")
END BLOCK

! Test 2: every edge joins two different vertices from 1 to 8
BLOCK
  INTEGER(I4B) :: con(2, 12)

  con = EdgeConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                    baseContinuity="H1")
  CALL OK(ALL(con .GE. 1 .AND. con .LE. 8), "vertices are 1 to 8")
  CALL OK(ALL(con(1, :) .LT. con(2, :)), "start vertex < end vertex")
END BLOCK

END PROGRAM main
