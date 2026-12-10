!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Faces of a pyramid with FacetTopology_Pyramid

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: GetFacetTopology
USE ReferencePyramid_Method, ONLY: FacetTopology_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: ii
INTEGER(I4B), PARAMETER :: nodes(14) = [(100 + ii, ii=1, 14)]
!! global node numbers, 101 to 114

! Test 1: linear pyramid
BLOCK
  TYPE(ReferenceTopology_) :: ans(5)
  CALL FacetTopology_Pyramid(elemType=Pyramid5, nptrs=nodes(1:5), ans=ans)
  CALL OK(ALL(ans%xiDimension .EQ. 2), "Pyramid5: xiDimension")
  CALL OK(ans(1)%name .EQ. Quadrangle4 .AND. &
          ALL(ans(2:5)%name .EQ. Triangle3), "Pyramid5: names")
  CALL OK(HasNodes(ans(1), [1, 4, 3, 2]), "Pyramid5: face 1")
  CALL OK(HasNodes(ans(2), [2, 3, 5]), "Pyramid5: face 2")
  CALL OK(HasNodes(ans(3), [3, 4, 5]), "Pyramid5: face 3")
  CALL OK(HasNodes(ans(4), [1, 5, 4]), "Pyramid5: face 4")
  CALL OK(HasNodes(ans(5), [1, 2, 5]), "Pyramid5: face 5")
END BLOCK

! Test 2: quadratic pyramid without a centre node in the base
BLOCK
  TYPE(ReferenceTopology_) :: ans(5)
  CALL FacetTopology_Pyramid(elemType=Pyramid13, nptrs=nodes(1:13), ans=ans)
  CALL OK(ans(1)%name .EQ. Quadrangle8 .AND. &
          ALL(ans(2:5)%name .EQ. Triangle6), "Pyramid13: names")
  CALL OK(HasNodes(ans(1), [1, 4, 3, 2, 7, 11, 9, 6]), "Pyramid13: face 1")
  CALL OK(HasNodes(ans(2), [2, 3, 5, 9, 12, 10]), "Pyramid13: face 2")
  CALL OK(HasNodes(ans(3), [3, 4, 5, 11, 13, 12]), "Pyramid13: face 3")
  CALL OK(HasNodes(ans(4), [1, 5, 4, 8, 13, 7]), "Pyramid13: face 4")
  CALL OK(HasNodes(ans(5), [1, 2, 5, 6, 10, 8]), "Pyramid13: face 5")
END BLOCK

! Test 3: quadratic pyramid, called through GetFacetTopology
BLOCK
  TYPE(ReferenceTopology_) :: ans(5)
  CALL GetFacetTopology(elemType=Pyramid14, nptrs=nodes, ans=ans)
  CALL OK(ans(1)%name .EQ. Quadrangle9 .AND. &
          ALL(ans(2:5)%name .EQ. Triangle6), "Pyramid14: names")
  CALL OK(HasNodes(ans(1), [1, 4, 3, 2, 7, 11, 9, 6, 14]), &
          "Pyramid14: face 1")
END BLOCK

! Test 4: an unknown element type gives faces without nodes
BLOCK
  TYPE(ReferenceTopology_) :: ans(5)
  CALL FacetTopology_Pyramid(elemType=-1_I4B, nptrs=nodes, ans=ans)
  CALL OK(ALL(ans%name .EQ. 0), "unknown elemType: names")
  CALL OK(HasNodes(ans(1), [INTEGER(I4B) ::]), "unknown elemType: nodes")
END BLOCK

CONTAINS

FUNCTION HasNodes(topo, local) RESULT(ans)
  TYPE(ReferenceTopology_), INTENT(IN) :: topo
  INTEGER(I4B), INTENT(IN) :: local(:)
  !! expected local node numbers
  LOGICAL :: ans

  ans = ALLOCATED(topo%nptrs)
  IF (ans) ans = SIZE(topo%nptrs) .EQ. SIZE(local)
  IF (ans) ans = ALL(topo%nptrs .EQ. nodes(local))
END FUNCTION HasNodes

END PROGRAM main
