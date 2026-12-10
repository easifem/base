!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing that the edge elements of FacetElements_Quadrangle list
! all edge nodes, for a 16-node and a 4-node quadrangle

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Quadrangle16
USE GlobalData, ONLY: Quadrangle4
USE ReferenceQuadrangle_Method, ONLY: FacetElements_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 3, each edge has two end nodes and two interior nodes
BLOCK
  TYPE(ReferenceElement_) :: facets(4)

  CALL FacetElements_Quadrangle(elemType=Quadrangle16, nsd=2_I4B, &
                                ans=facets)
  CALL OK(HasNodes(facets(1), [1, 2, 5, 6]), "order 3: edge 1")
  CALL OK(HasNodes(facets(2), [2, 3, 7, 8]), "order 3: edge 2")
  CALL OK(HasNodes(facets(3), [3, 4, 9, 10]), "order 3: edge 3")
  CALL OK(HasNodes(facets(4), [4, 1, 11, 12]), "order 3: edge 4")
END BLOCK

! Test 2: order 1, each edge has only the two end nodes
BLOCK
  TYPE(ReferenceElement_) :: facets(4)

  CALL FacetElements_Quadrangle(elemType=Quadrangle4, nsd=2_I4B, &
                                ans=facets)
  CALL OK(HasNodes(facets(1), [1, 2]), "order 1: edge 1")
  CALL OK(HasNodes(facets(4), [4, 1]), "order 1: edge 4")
END BLOCK

CONTAINS

! True if the last topology entry of the edge lists exactly these nodes
FUNCTION HasNodes(facet, nodes) RESULT(ans)
  TYPE(ReferenceElement_), INTENT(IN) :: facet
  !! edge element
  INTEGER(I4B), INTENT(IN) :: nodes(:)
  !! expected node numbers
  LOGICAL(LGT) :: ans
  !! result

  INTEGER(I4B) :: n

  n = SIZE(facet%topology)
  ans = SIZE(facet%topology(n)%nptrs) .EQ. SIZE(nodes)
  IF (ans) ans = ALL(facet%topology(n)%nptrs .EQ. nodes)
END FUNCTION HasNodes

END PROGRAM main
