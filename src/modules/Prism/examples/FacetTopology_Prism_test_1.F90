!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing FacetTopology_Prism for Prism6, Prism15 and Prism18

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferencePrism_Method, ONLY: FacetTopology_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTopology_) :: ans(5)
INTEGER(I4B) :: ii

! Test 1: linear prism, nodes 101 to 106
CALL FacetTopology_Prism(elemType=Prism6, nptrs=[(100 + ii, ii=1, 6)], &
                         ans=ans)
CALL OK(ALL(ans%name .EQ. [Triangle3, Quadrangle4, Quadrangle4, &
                           Quadrangle4, Triangle3]), "Prism6: names")
CALL OK(ALL(ans%xiDimension .EQ. 2), "Prism6: xiDimension is 2")
CALL CheckNodes(1_I4B, [101, 103, 102], "Prism6: facet 1")
CALL CheckNodes(2_I4B, [102, 103, 106, 105], "Prism6: facet 2")
CALL CheckNodes(3_I4B, [101, 102, 105, 104], "Prism6: facet 3")
CALL CheckNodes(4_I4B, [101, 104, 106, 103], "Prism6: facet 4")
CALL CheckNodes(5_I4B, [104, 105, 106], "Prism6: facet 5")

! Test 2: quadratic prism without centre nodes
CALL FacetTopology_Prism(elemType=Prism15, nptrs=[(ii, ii=1, 15)], ans=ans)
CALL OK(ALL(ans%name .EQ. [Triangle6, Quadrangle8, Quadrangle8, &
                           Quadrangle8, Triangle6]), "Prism15: names")
CALL CheckNodes(1_I4B, [1, 3, 2, 8, 10, 7], "Prism15: facet 1")
CALL CheckNodes(2_I4B, [2, 3, 6, 5, 10, 12, 15, 11], "Prism15: facet 2")
CALL CheckNodes(3_I4B, [1, 2, 5, 4, 7, 11, 13, 9], "Prism15: facet 3")
CALL CheckNodes(4_I4B, [1, 4, 6, 3, 9, 14, 12, 8], "Prism15: facet 4")
CALL CheckNodes(5_I4B, [4, 5, 6, 13, 15, 14], "Prism15: facet 5")

! Test 3: quadratic prism with centre nodes
CALL FacetTopology_Prism(elemType=Prism18, nptrs=[(ii, ii=1, 18)], ans=ans)
CALL OK(ALL(ans%name .EQ. [Triangle6, Quadrangle9, Quadrangle9, &
                           Quadrangle9, Triangle6]), "Prism18: names")
CALL CheckNodes(1_I4B, [1, 3, 2, 8, 10, 7], "Prism18: facet 1")
CALL CheckNodes(2_I4B, [2, 3, 6, 5, 10, 12, 15, 11, 18], &
                "Prism18: facet 2")
CALL CheckNodes(3_I4B, [1, 2, 5, 4, 7, 11, 13, 9, 16], "Prism18: facet 3")
CALL CheckNodes(4_I4B, [1, 4, 6, 3, 9, 14, 12, 8, 17], "Prism18: facet 4")

CONTAINS

! Checks the nodes of one facet
SUBROUTINE CheckNodes(iface, nptrs, label)
  INTEGER(I4B), INTENT(IN) :: iface
  !! Facet number
  INTEGER(I4B), INTENT(IN) :: nptrs(:)
  !! Expected node numbers
  CHARACTER(*), INTENT(IN) :: label
  !! Label of the check
  LOGICAL :: isok

  isok = ALLOCATED(ans(iface)%nptrs)
  IF (isok) isok = SIZE(ans(iface)%nptrs) .EQ. SIZE(nptrs)
  IF (isok) isok = ALL(ans(iface)%nptrs .EQ. nptrs)
  CALL OK(isok, label)
END SUBROUTINE CheckNodes

END PROGRAM main
