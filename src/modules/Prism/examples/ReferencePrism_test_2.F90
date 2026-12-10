!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing the face topology of a reference prism

PROGRAM main
USE BaseType, ONLY: ReferencePrism_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE ReferencePrism_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! The faces come after 6 points and 9 edges
INTEGER(I4B), PARAMETER :: offset = 15
TYPE(ReferencePrism_) :: obj

CALL Initiate(obj=obj, nsd=3_I4B)

! Test 1: type and nodes of each face
CALL CheckFace(1_I4B, Triangle3, [1, 3, 2], "face 1")
CALL CheckFace(2_I4B, Quadrangle4, [2, 3, 6, 5], "face 2")
CALL CheckFace(3_I4B, Quadrangle4, [1, 2, 5, 4], "face 3")
CALL CheckFace(4_I4B, Quadrangle4, [1, 4, 6, 3], "face 4")
CALL CheckFace(5_I4B, Triangle3, [4, 5, 6], "face 5")

CONTAINS

! Checks the type, dimension and nodes of one face
SUBROUTINE CheckFace(iface, name, nptrs, label)
  INTEGER(I4B), INTENT(IN) :: iface
  !! Face number
  INTEGER(I4B), INTENT(IN) :: name
  !! Expected element type of the face
  INTEGER(I4B), INTENT(IN) :: nptrs(:)
  !! Expected node numbers of the face
  CHARACTER(*), INTENT(IN) :: label
  !! Label of the checks
  LOGICAL :: isok

  ASSOCIATE (topo => obj%topology(offset + iface))
    CALL OK(topo%name .EQ. name, label//": element type")
    CALL OK(topo%xiDimension .EQ. 2, label//": xiDimension is 2")
    isok = SIZE(topo%nptrs) .EQ. SIZE(nptrs)
    IF (isok) isok = ALL(topo%nptrs .EQ. nptrs)
    CALL OK(isok, label//": nodes")
  END ASSOCIATE
END SUBROUTINE CheckFace

END PROGRAM main
