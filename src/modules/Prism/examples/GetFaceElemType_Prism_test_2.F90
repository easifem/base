!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetFaceElemType_Prism for quadratic prisms

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle6
USE ReferencePrism_Method, ONLY: GetFaceElemType_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all faces of a 15-node prism
BLOCK
  INTEGER(I4B) :: faceType(5), tFaceNodes(5)
  CALL GetFaceElemType_Prism(elemType=Prism15, faceElemType=faceType, &
                             tFaceNodes=tFaceNodes)
  CALL OK(ALL(faceType .EQ. [Triangle6, Quadrangle8, Quadrangle8, &
                             Quadrangle8, Triangle6]), "Prism15 face types")
  CALL OK(ALL(tFaceNodes .EQ. [6, 8, 8, 8, 6]), "Prism15 nodes per face")
END BLOCK

! Test 2: one quadrangle face of an 18-node prism
BLOCK
  INTEGER(I4B) :: faceType, tFaceNodes
  CALL GetFaceElemType_Prism(elemType=Prism18, localFaceNumber=3_I4B, &
                             faceElemType=faceType, tFaceNodes=tFaceNodes)
  CALL OK(faceType .EQ. Quadrangle9, "Prism18 face 3 is Quadrangle9")
  CALL OK(tFaceNodes .EQ. 9, "Prism18 face 3 has 9 nodes")
END BLOCK

END PROGRAM main
