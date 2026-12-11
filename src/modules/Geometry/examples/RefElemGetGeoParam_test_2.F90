!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Geometry parameters of a point with RefElemGetGeoParam
!
! Description:
!   A point has 1 node, 0 edges, 0 faces and 1 cell. It has no
!   connectivity, so RefElemGetGeoParam leaves the arrays unchanged.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Point1
USE ReferenceElement_Method, ONLY: RefElemGetGeoParam
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: counts
BLOCK
  INTEGER(I4B) :: tNodes, tEdges, tFaces, tCells
  CALL RefElemGetGeoParam(elemType=Point1, tNodes=tNodes, &
                          tEdges=tEdges, tFaces=tFaces, tCells=tCells)
  CALL OK(tNodes .EQ. 1, "Point1: tNodes")
  CALL OK(tEdges .EQ. 0, "Point1: tEdges")
  CALL OK(tFaces .EQ. 0, "Point1: tFaces")
  CALL OK(tCells .EQ. 1, "Point1: tCells")
END BLOCK

! Test 2: the arrays stay unchanged
BLOCK
  INTEGER(I4B) :: faceElemType(2), tFaceNodes(2), edgeCon(2, 2), faceCon(2, 2)
  faceElemType = -7
  tFaceNodes = -7
  edgeCon = -7
  faceCon = -7
  CALL RefElemGetGeoParam(elemType=Point1, edgeCon=edgeCon, &
                          faceCon=faceCon, faceElemType=faceElemType, &
                          tFaceNodes=tFaceNodes, order=1_I4B)
  CALL OK(ALL(faceElemType .EQ. -7), "Point1: faceElemType unchanged")
  CALL OK(ALL(tFaceNodes .EQ. -7), "Point1: tFaceNodes unchanged")
  CALL OK(ALL(edgeCon .EQ. -7), "Point1: edgeCon unchanged")
  CALL OK(ALL(faceCon .EQ. -7), "Point1: faceCon unchanged")
END BLOCK

END PROGRAM main
