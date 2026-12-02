!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetFaceElemType_Prism for the linear prism

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE ReferencePrism_Method, ONLY: GetFaceElemType_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all faces, elemType omitted
BLOCK
  INTEGER(I4B) :: faceType(5), tFaceNodes(5)
  CALL GetFaceElemType_Prism(faceElemType=faceType, tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceType .EQ. [Triangle3, Quadrangle4, Quadrangle4, &
                             Quadrangle4, Triangle3]), "face types")
  CALL OK(ALL(tFaceNodes .EQ. [3, 4, 4, 4, 3]), "nodes per face")
END BLOCK

! Test 2: one triangle face and one quadrangle face
BLOCK
  INTEGER(I4B) :: faceType, tFaceNodes
  CALL GetFaceElemType_Prism(elemType=Prism6, localFaceNumber=5_I4B, &
                             faceElemType=faceType, tFaceNodes=tFaceNodes)
  CALL OK(faceType .EQ. Triangle3, "face 5 is Triangle3")
  CALL OK(tFaceNodes .EQ. 3, "face 5 has 3 nodes")
  CALL GetFaceElemType_Prism(elemType=Prism6, localFaceNumber=2_I4B, &
                             faceElemType=faceType, tFaceNodes=tFaceNodes)
  CALL OK(faceType .EQ. Quadrangle4, "face 2 is Quadrangle4")
  CALL OK(tFaceNodes .EQ. 4, "face 2 has 4 nodes")
END BLOCK

END PROGRAM main
