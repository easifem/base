!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: GetFaceElemType_Pyramid for every face and for unknown types

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferencePyramid_Method, ONLY: GetFaceElemType_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all faces and one face at a time give the same result
CALL CheckFaces(Pyramid5, [Quadrangle4, Triangle3], [4, 3], "Pyramid5")
CALL CheckFaces(Pyramid13, [Quadrangle8, Triangle6], [8, 6], "Pyramid13")
CALL CheckFaces(Pyramid14, [Quadrangle9, Triangle6], [9, 6], "Pyramid14")

! Test 2: without elemType the routine uses Pyramid5
BLOCK
  INTEGER(I4B) :: types(5), nodes(5)
  CALL GetFaceElemType_Pyramid(faceElemType=types, tFaceNodes=nodes)
  CALL OK(types(1) .EQ. Quadrangle4 .AND. ALL(types(2:5) .EQ. Triangle3), &
          "default elemType: face types")
  CALL OK(ALL(nodes .EQ. [4, 3, 3, 3, 3]), "default elemType: face nodes")
END BLOCK

! Test 3: unknown element type or face number gives 0
BLOCK
  INTEGER(I4B) :: types(5), nodes(5), atype, anode
  types = -7
  nodes = -7
  CALL GetFaceElemType_Pyramid(elemType=-1_I4B, faceElemType=types, &
                               tFaceNodes=nodes)
  CALL OK(ALL(types .EQ. 0) .AND. ALL(nodes .EQ. 0), "unknown elemType")

  CALL GetFaceElemType_Pyramid(elemType=Pyramid5, localFaceNumber=6_I4B, &
                               faceElemType=atype, tFaceNodes=anode)
  CALL OK(atype .EQ. 0 .AND. anode .EQ. 0, "unknown face number")
END BLOCK

CONTAINS

SUBROUTINE CheckFaces(elemType, wantType, wantNodes, msg)
  INTEGER(I4B), INTENT(IN) :: elemType
  INTEGER(I4B), INTENT(IN) :: wantType(2)
  !! expected type of the quadrangle face and of the triangle faces
  INTEGER(I4B), INTENT(IN) :: wantNodes(2)
  !! expected number of nodes in these faces
  CHARACTER(*), INTENT(IN) :: msg
  INTEGER(I4B) :: types(5), nodes(5), atype, anode, iface
  LOGICAL :: isok

  CALL GetFaceElemType_Pyramid(elemType=elemType, faceElemType=types, &
                               tFaceNodes=nodes)
  CALL OK(types(1) .EQ. wantType(1) .AND. &
          ALL(types(2:5) .EQ. wantType(2)), msg//": face types")
  CALL OK(nodes(1) .EQ. wantNodes(1) .AND. &
          ALL(nodes(2:5) .EQ. wantNodes(2)), msg//": face nodes")

  isok = .TRUE.
  DO iface = 1, 5
    CALL GetFaceElemType_Pyramid(elemType=elemType, localFaceNumber=iface, &
                                 faceElemType=atype, tFaceNodes=anode)
    isok = isok .AND. atype .EQ. types(iface) .AND. anode .EQ. nodes(iface)
  END DO
  CALL OK(isok, msg//": one face at a time")
END SUBROUTINE CheckFaces

END PROGRAM main
