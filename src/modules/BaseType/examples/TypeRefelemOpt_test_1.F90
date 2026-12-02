!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the topology tables of TypeRefelemOpt
!
! The tables are indexed by the topology number (point = 1, line = 2,
! ..., pyramid = 8).

PROGRAM main
USE BaseType, ONLY: elem => TypeElemNameOpt
USE BaseType, ONLY: opt => TypeRefelemOpt
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the names follow the topology numbers
BLOCK
  INTEGER(I4B) :: names(8)
  names = opt%elemTopologyname
  CALL OK(names(opt%point) .EQ. elem%point, "point")
  CALL OK(names(opt%line) .EQ. elem%line, "line")
  CALL OK(names(opt%triangle) .EQ. elem%triangle, "triangle")
  CALL OK(names(opt%quadrangle) .EQ. elem%quadrangle, "quadrangle")
  CALL OK(names(opt%tetrahedron) .EQ. elem%tetrahedron, "tetrahedron")
  CALL OK(names(opt%hexahedron) .EQ. elem%hexahedron, "hexahedron")
  CALL OK(names(opt%prism) .EQ. elem%prism, "prism")
  CALL OK(names(opt%pyramid) .EQ. elem%pyramid, "pyramid")
END BLOCK

! Test 2: Euler formula of the 3D elements
BLOCK
  INTEGER(I4B) :: euler(8)
  euler = opt%tPoints - opt%tEdges + opt%tFaces
  CALL OK(ALL(euler(opt%tetrahedron:opt%pyramid) .EQ. 2), &
          "points - edges + faces = 2")
END BLOCK

! Test 3: a polygon has as many faces as points
BLOCK
  INTEGER(I4B) :: tFaces(8), tPoints(8)
  tFaces = opt%tFaces
  tPoints = opt%tPoints
  CALL OK(tFaces(opt%line) .EQ. tPoints(opt%line), "line")
  CALL OK(tFaces(opt%triangle) .EQ. tPoints(opt%triangle), "triangle")
  CALL OK(tFaces(opt%quadrangle) .EQ. tPoints(opt%quadrangle), &
          "quadrangle")
END BLOCK

! Test 4: the maximum sizes cover every element
BLOCK
  CALL OK(opt%maxFaces .GE. MAXVAL(opt%tFaces), "maxFaces")
  CALL OK(opt%maxEdges .GE. MAXVAL(opt%tEdges), "maxEdges")
  CALL OK(opt%maxPoints .GE. MAXVAL(opt%tPoints), "maxPoints")
END BLOCK

! Test 5: the number of topologies adds up
BLOCK
  CALL OK(opt%tElemTopologyType .EQ. opt%tElemTopologyType_0D &
          + opt%tElemTopologyType_1D + opt%tElemTopologyType_2D &
          + opt%tElemTopologyType_3D, "tElemTopologyType")
END BLOCK

! Test 6: types of the faces
BLOCK
  INTEGER(I4B) :: fline(2), ftri(3), fquad(4), ftet(4), fhex(6)
  fline = opt%faceElemTypeLine
  ftri = opt%faceElemTypeTriangle
  fquad = opt%faceElemTypeQuadrangle
  ftet = opt%faceElemTypeTetrahedron
  fhex = opt%faceElemTypeHexahedron
  CALL OK(ALL(fline .EQ. elem%point), "face of line")
  CALL OK(ALL(ftri .EQ. elem%line), "face of triangle")
  CALL OK(ALL(fquad .EQ. elem%line), "face of quadrangle")
  CALL OK(ALL(ftet .EQ. elem%triangle), "face of tetrahedron")
  CALL OK(ALL(fhex .EQ. elem%quadrangle), "face of hexahedron")
END BLOCK

END PROGRAM main
