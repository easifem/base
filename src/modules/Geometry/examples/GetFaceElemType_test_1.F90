!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Element type of the faces of an element with GetFaceElemType
!
! Description:
!   GetFaceElemType returns the element type and the number of nodes of
!   each face of an element. The first form fills arrays for all faces;
!   the second form returns the values of one local face.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: GetFaceElemType
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all faces of a Triangle3
BLOCK
  INTEGER(I4B) :: faceElemType(3), tFaceNodes(3)
  CALL GetFaceElemType(elemType=Triangle3, faceElemType=faceElemType, &
                       tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. Line2), "Triangle3: faces are Line2")
  CALL OK(ALL(tFaceNodes .EQ. 2), "Triangle3: 2 nodes per face")
END BLOCK

! Test 2: all faces of a Hexahedron27
BLOCK
  INTEGER(I4B) :: faceElemType(6), tFaceNodes(6)
  CALL GetFaceElemType(elemType=Hexahedron27, faceElemType=faceElemType, &
                       tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. Quadrangle9), &
          "Hexahedron27: faces are Quadrangle9")
  CALL OK(ALL(tFaceNodes .EQ. 9), "Hexahedron27: 9 nodes per face")
END BLOCK

! Test 3: one face of a line
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes
  CALL GetFaceElemType(elemType=Line2, localFaceNumber=2_I4B, &
                       faceElemType=faceElemType, tFaceNodes=tFaceNodes)
  CALL OK(faceElemType .EQ. Point1 .AND. tFaceNodes .EQ. 1, &
          "Line2: face 2 is a point")
END BLOCK

! Test 4: one face of an unknown element type gives zeros
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes
  CALL GetFaceElemType(elemType=-1_I4B, localFaceNumber=1_I4B, &
                       faceElemType=faceElemType, tFaceNodes=tFaceNodes)
  CALL OK(faceElemType .EQ. 0 .AND. tFaceNodes .EQ. 0, "unknown element")
END BLOCK

END PROGRAM main
