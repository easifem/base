!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing GetFaceElemType_Pyramid for the linear pyramid

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE ReferencePyramid_Method, ONLY: GetFaceElemType_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: type and size of all faces at once
BLOCK
  INTEGER(I4B) :: faceElemType(5), tFaceNodes(5)
  CALL GetFaceElemType_Pyramid(elemType=Pyramid5, &
                               faceElemType=faceElemType, &
                               tFaceNodes=tFaceNodes)
  CALL OK(faceElemType(1) == Quadrangle4 .AND. &
          ALL(faceElemType(2:5) == Triangle3), &
          "GetFaceElemType_Pyramid1: face types")
  CALL OK(ALL(tFaceNodes == [4, 3, 3, 3, 3]), &
          "GetFaceElemType_Pyramid1: face nodes")
END BLOCK

! Test 2: type and size of one face
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes
  CALL GetFaceElemType_Pyramid(elemType=Pyramid5, localFaceNumber=1, &
                               faceElemType=faceElemType, &
                               tFaceNodes=tFaceNodes)
  CALL OK(faceElemType == Quadrangle4 .AND. tFaceNodes == 4, &
          "GetFaceElemType_Pyramid2: face 1 is the base")
  CALL GetFaceElemType_Pyramid(elemType=Pyramid5, localFaceNumber=3, &
                               faceElemType=faceElemType, &
                               tFaceNodes=tFaceNodes)
  CALL OK(faceElemType == Triangle3 .AND. tFaceNodes == 3, &
          "GetFaceElemType_Pyramid2: face 3 is a triangle")
END BLOCK
END PROGRAM main
