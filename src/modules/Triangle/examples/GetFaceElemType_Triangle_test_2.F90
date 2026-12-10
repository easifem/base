!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceElemType_Triangle for incomplete and high order
! elements, for a missing elemType and for an unknown elemType

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line10
USE GlobalData, ONLY: Line11
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line5
USE GlobalData, ONLY: Line6
USE GlobalData, ONLY: Line7
USE GlobalData, ONLY: Line8
USE GlobalData, ONLY: Line9
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle12
USE GlobalData, ONLY: Triangle15b
USE GlobalData, ONLY: Triangle18
USE GlobalData, ONLY: Triangle21b
USE GlobalData, ONLY: Triangle24
USE GlobalData, ONLY: Triangle27
USE GlobalData, ONLY: Triangle28
USE GlobalData, ONLY: Triangle30
USE GlobalData, ONLY: Triangle36
USE GlobalData, ONLY: Triangle45
USE GlobalData, ONLY: Triangle55
USE GlobalData, ONLY: Triangle66
USE ReferenceTriangle_Method, ONLY: GetFaceElemType_Triangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 12
INTEGER(I4B), PARAMETER :: types(n) = [Triangle12, Triangle15b, &
                           Triangle18, Triangle21b, Triangle24, Triangle27, &
                           Triangle30, Triangle28, Triangle36, Triangle45, &
                                       Triangle55, Triangle66]
INTEGER(I4B), PARAMETER :: faces(n) = [Line5, Line6, Line7, Line8, Line9, &
                          Line10, Line11, Line7, Line8, Line9, Line10, Line11]
INTEGER(I4B), PARAMETER :: nodes(n) = [5, 6, 7, 8, 9, 10, 11, 7, 8, 9, 10, 11]

! Test 1: all faces (overload 1)
BLOCK
  INTEGER(I4B) :: faceElemType(3), tFaceNodes(3), ii
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, n
    faceElemType = -1
    tFaceNodes = -1
    CALL GetFaceElemType_Triangle(elemType=types(ii), &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
    isok = isok .AND. ALL(faceElemType .EQ. faces(ii)) &
           .AND. ALL(tFaceNodes .EQ. nodes(ii))
  END DO
  CALL OK(isok, "all faces of every element type")
END BLOCK

! Test 2: one face (overload 2)
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes, ii
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, n
    faceElemType = -1
    tFaceNodes = -1
    CALL GetFaceElemType_Triangle(elemType=types(ii), &
                                  localFaceNumber=3_I4B, &
                                  faceElemType=faceElemType, &
                                  tFaceNodes=tFaceNodes)
    isok = isok .AND. (faceElemType .EQ. faces(ii)) &
           .AND. (tFaceNodes .EQ. nodes(ii))
  END DO
  CALL OK(isok, "one face of every element type")
END BLOCK

! Test 3: without elemType, overload 2 uses the linear triangle
BLOCK
  INTEGER(I4B) :: faceElemType, tFaceNodes

  CALL GetFaceElemType_Triangle(localFaceNumber=1_I4B, &
                                faceElemType=faceElemType, &
                                tFaceNodes=tFaceNodes)
  CALL OK(faceElemType .EQ. Line2 .AND. tFaceNodes .EQ. 2, &
          "default element type: face is Line2")
END BLOCK

! Test 4: an element that is not a triangle
! Overload 1 changes nothing, overload 2 gives 0
BLOCK
  INTEGER(I4B) :: types3(3), nodes3(3), type1, nodes1

  types3 = -1
  nodes3 = -1
  CALL GetFaceElemType_Triangle(elemType=Quadrangle4, &
                                faceElemType=types3, tFaceNodes=nodes3)
  CALL OK(ALL(types3 .EQ. -1) .AND. ALL(nodes3 .EQ. -1), &
          "not a triangle: overload 1 changes nothing")

  CALL GetFaceElemType_Triangle(elemType=Quadrangle4, &
                                localFaceNumber=1_I4B, &
                                faceElemType=type1, tFaceNodes=nodes1)
  CALL OK(type1 .EQ. 0 .AND. nodes1 .EQ. 0, &
          "not a triangle: overload 2 gives 0")
END BLOCK

END PROGRAM main
