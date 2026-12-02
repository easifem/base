!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing both forms of GetFaceElemType_Hexahedron

PROGRAM main
USE GlobalData, ONLY: Hexahedron125
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Hexahedron64
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle16
USE GlobalData, ONLY: Quadrangle25
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE ReferenceHexahedron_Method, ONLY: GetFaceElemType_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all faces, default element type is Hexahedron8
BLOCK
  INTEGER(I4B) :: faceElemType(6), tFaceNodes(6)

  CALL GetFaceElemType_Hexahedron(faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. Quadrangle4), "default: Quadrangle4")
  CALL OK(ALL(tFaceNodes .EQ. 4), "default: 4 nodes per face")
END BLOCK

! Test 2: all faces of Hexahedron27 and Hexahedron64
BLOCK
  INTEGER(I4B) :: faceElemType(6), tFaceNodes(6)

  CALL GetFaceElemType_Hexahedron(elemType=Hexahedron27, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. Quadrangle9), "Hexahedron27: Quadrangle9")
  CALL OK(ALL(tFaceNodes .EQ. 9), "Hexahedron27: 9 nodes per face")

  CALL GetFaceElemType_Hexahedron(elemType=Hexahedron64, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. Quadrangle16), &
          "Hexahedron64: Quadrangle16")
  CALL OK(ALL(tFaceNodes .EQ. 16), "Hexahedron64: 16 nodes per face")
END BLOCK

! Test 3: all faces of Hexahedron125
BLOCK
  INTEGER(I4B) :: faceElemType(6), tFaceNodes(6)

  faceElemType = -1
  tFaceNodes = -1
  CALL GetFaceElemType_Hexahedron(elemType=Hexahedron125, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceElemType .EQ. Quadrangle25), &
          "Hexahedron125: Quadrangle25")
  CALL OK(ALL(tFaceNodes .EQ. 25), "Hexahedron125: 25 nodes per face")
END BLOCK

! Test 4: one face, given by its local number
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes

  CALL GetFaceElemType_Hexahedron(elemType=Hexahedron20, &
                                  localFaceNumber=3_I4B, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
  CALL OK(faceElemType .EQ. Quadrangle8, "Hexahedron20 face 3: Quadrangle8")
  CALL OK(tFaceNodes .EQ. 8, "Hexahedron20 face 3: 8 nodes")
END BLOCK

END PROGRAM main
