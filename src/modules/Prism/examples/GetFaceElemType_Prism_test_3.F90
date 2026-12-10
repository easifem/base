!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing GetFaceElemType_Prism for every face of every prism

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferencePrism_Method, ONLY: GetFaceElemType_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: all faces and single faces of each prism type
CALL CheckPrism(Prism6, [Triangle3, 3_I4B], [Quadrangle4, 4_I4B], "Prism6")
CALL CheckPrism(Prism15, [Triangle6, 6_I4B], [Quadrangle8, 8_I4B], &
                "Prism15")
CALL CheckPrism(Prism18, [Triangle6, 6_I4B], [Quadrangle9, 9_I4B], &
                "Prism18")

! Test 2: an unknown element type gives 0
CALL CheckPrism(-1_I4B, [0_I4B, 0_I4B], [0_I4B, 0_I4B], "unknown type")

! Test 3: a face number outside 1 to 5 gives 0
BLOCK
  INTEGER(I4B) :: faceType, tFaceNodes
  CALL GetFaceElemType_Prism(elemType=Prism6, localFaceNumber=6_I4B, &
                             faceElemType=faceType, tFaceNodes=tFaceNodes)
  CALL OK(faceType .EQ. 0 .AND. tFaceNodes .EQ. 0, "face 6 gives 0")
  CALL GetFaceElemType_Prism(elemType=Prism6, localFaceNumber=0_I4B, &
                             faceElemType=faceType, tFaceNodes=tFaceNodes)
  CALL OK(faceType .EQ. 0 .AND. tFaceNodes .EQ. 0, "face 0 gives 0")
END BLOCK

CONTAINS

! Checks both forms of the routine for one prism type
SUBROUTINE CheckPrism(elemType, tri, quad, label)
  INTEGER(I4B), INTENT(IN) :: elemType
  !! Element type of the prism
  INTEGER(I4B), INTENT(IN) :: tri(2)
  !! Expected type and number of nodes of faces 1 and 5
  INTEGER(I4B), INTENT(IN) :: quad(2)
  !! Expected type and number of nodes of faces 2, 3 and 4
  CHARACTER(*), INTENT(IN) :: label
  !! Label of the checks

  INTEGER(I4B) :: types(5), nodes(5), types0(5), nodes0(5), ii

  types0 = [tri(1), quad(1), quad(1), quad(1), tri(1)]
  nodes0 = [tri(2), quad(2), quad(2), quad(2), tri(2)]

  CALL GetFaceElemType_Prism(elemType=elemType, faceElemType=types, &
                             tFaceNodes=nodes)
  CALL OK(ALL(types .EQ. types0), label//": all face types")
  CALL OK(ALL(nodes .EQ. nodes0), label//": all face nodes")

  DO ii = 1, 5
    CALL GetFaceElemType_Prism(elemType=elemType, localFaceNumber=ii, &
                               faceElemType=types(ii), tFaceNodes=nodes(ii))
  END DO
  CALL OK(ALL(types .EQ. types0), label//": face types one by one")
  CALL OK(ALL(nodes .EQ. nodes0), label//": face nodes one by one")
END SUBROUTINE CheckPrism

END PROGRAM main
