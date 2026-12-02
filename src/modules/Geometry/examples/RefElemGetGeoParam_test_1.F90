!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Geometry parameters of an element with RefElemGetGeoParam
!
! Description:
!   RefElemGetGeoParam returns, in one call, the number of nodes, edges,
!   faces and cells of an element, and optionally its edge and face
!   connectivity and the element type of each face. Each output is
!   optional.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: RefElemGetGeoParam
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: counts of a Triangle6
BLOCK
  INTEGER(I4B) :: tNodes, tEdges, tFaces, tCells
  CALL RefElemGetGeoParam(elemType=Triangle6, tNodes=tNodes, &
                          tEdges=tEdges, tFaces=tFaces, tCells=tCells)
  CALL OK(tNodes .EQ. 6, "Triangle6: tNodes")
  CALL OK(tEdges .EQ. 3, "Triangle6: tEdges")
  CALL OK(tFaces .EQ. 3, "Triangle6: tFaces")
  CALL OK(tCells .EQ. 1, "Triangle6: tCells")
END BLOCK

! Test 2: face element types and face nodes of a Triangle6
BLOCK
  INTEGER(I4B) :: faceElemType(3), tFaceNodes(3)
  CALL RefElemGetGeoParam(elemType=Triangle6, faceElemType=faceElemType, &
                          tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. Line3), "Triangle6: faces are Line3")
  CALL OK(ALL(tFaceNodes .EQ. 3), "Triangle6: 3 nodes per face")
END BLOCK

! Test 3: Lagrange face connectivity of a Quadrangle4
BLOCK
  INTEGER(I4B) :: faceCon(2, 4)
  CALL RefElemGetGeoParam(elemType=Quadrangle4, faceCon=faceCon, &
                          faceOpt=2_I4B, order=1_I4B)
  CALL OK(ALL(faceCon(:, 1) .EQ. [1, 2]) .AND. &
          ALL(faceCon(:, 2) .EQ. [2, 3]) .AND. &
          ALL(faceCon(:, 3) .EQ. [3, 4]) .AND. &
          ALL(faceCon(:, 4) .EQ. [4, 1]), "Quadrangle4: face connectivity")
END BLOCK

! Test 4: a hexahedron has 8 nodes, 12 edges and 6 faces
BLOCK
  INTEGER(I4B) :: tNodes, tEdges, tFaces
  CALL RefElemGetGeoParam(elemType=Hexahedron8, tNodes=tNodes, &
                          tEdges=tEdges, tFaces=tFaces)
  CALL OK(tNodes .EQ. 8 .AND. tEdges .EQ. 12 .AND. tFaces .EQ. 6, &
          "Hexahedron8: counts")
END BLOCK

! Test 5: a line has no edges; its two end points are its faces
BLOCK
  INTEGER(I4B) :: tNodes, tEdges, tFaces
  CALL RefElemGetGeoParam(elemType=Line2, tNodes=tNodes, &
                          tEdges=tEdges, tFaces=tFaces)
  CALL OK(tNodes .EQ. 2 .AND. tEdges .EQ. 0 .AND. tFaces .EQ. 2, &
          "Line2: counts")
END BLOCK

! Test 6: an unknown element type gives zeros
BLOCK
  INTEGER(I4B) :: tNodes, tEdges, tFaces
  CALL RefElemGetGeoParam(elemType=-1_I4B, tNodes=tNodes, &
                          tEdges=tEdges, tFaces=tFaces)
  CALL OK(tNodes .EQ. 0 .AND. tEdges .EQ. 0 .AND. tFaces .EQ. 0, &
          "unknown element: zeros")
END BLOCK

END PROGRAM main
