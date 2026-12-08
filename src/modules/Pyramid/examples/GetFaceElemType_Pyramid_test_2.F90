!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetFaceElemType_Pyramid for quadratic pyramids

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle6
USE ReferencePyramid_Method, ONLY: GetFaceElemType_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Pyramid13 has a Quadrangle8 base and Triangle6 sides
BLOCK
  INTEGER(I4B) :: faceElemType(5), tFaceNodes(5)
  CALL GetFaceElemType_Pyramid(elemType=Pyramid13, &
                               faceElemType=faceElemType, &
                               tFaceNodes=tFaceNodes)
  CALL OK(faceElemType(1) == Quadrangle8 .AND. &
          ALL(faceElemType(2:5) == Triangle6), &
          "GetFaceElemType_Pyramid1: Pyramid13 face types")
  CALL OK(ALL(tFaceNodes == [8, 6, 6, 6, 6]), &
          "GetFaceElemType_Pyramid1: Pyramid13 face nodes")
END BLOCK

! Test 2: Pyramid14 has a Quadrangle9 base
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes
  CALL GetFaceElemType_Pyramid(elemType=Pyramid14, localFaceNumber=1, &
                               faceElemType=faceElemType, &
                               tFaceNodes=tFaceNodes)
  CALL OK(faceElemType == Quadrangle9 .AND. tFaceNodes == 9, &
          "GetFaceElemType_Pyramid2: Pyramid14 base")
END BLOCK
END PROGRAM main
