!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing FacetConnectivity_Hexahedron, local vertices of the 6
! faces

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Lagrange faces: back, front, left, right, bottom, top
BLOCK
  INTEGER(I4B) :: con(4, 6), expected(4, 6)

  expected = RESHAPE([1, 4, 3, 2, 5, 6, 7, 8, 1, 5, 8, 4, &
                      2, 3, 7, 6, 1, 2, 6, 5, 3, 4, 8, 7], [4, 6])
  con = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                     baseContinuity="H1")
  CALL OK(ALL(con .EQ. expected), "Lagrange H1: 6 faces")
END BLOCK

! Test 2: hierarchical faces use the same mesh order
BLOCK
  INTEGER(I4B) :: con(4, 6), expected(4, 6)

  expected = RESHAPE([1, 4, 3, 2, 5, 6, 7, 8, 1, 5, 8, 4, &
                      2, 3, 7, 6, 1, 2, 6, 5, 3, 4, 8, 7], [4, 6])
  con = FacetConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                     baseContinuity="H1")
  CALL OK(ALL(con .EQ. expected), "hierarchy H1: same as the mesh order")
END BLOCK

! Test 3: the input names are not case sensitive
BLOCK
  INTEGER(I4B) :: con1(4, 6), con2(4, 6)

  con1 = FacetConnectivity_Hexahedron(baseInterpol="Orthogonal", &
                                      baseContinuity="H1")
  con2 = FacetConnectivity_Hexahedron(baseInterpol="HIERARCHY", &
                                      baseContinuity="H1")
  CALL OK(ALL(con1 .EQ. con2), "Orthogonal equals HIERARCHY")
END BLOCK

END PROGRAM main
