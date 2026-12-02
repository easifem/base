!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing FacetElements_Hexahedron built from an element type

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE ReferenceHexahedron_Method, ONLY: FacetElements_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: facets of Hexahedron8
BLOCK
  TYPE(ReferenceElement_) :: facets(6)

  CALL FacetElements_Hexahedron(elemType=Hexahedron8, nsd=3_I4B, &
                                ans=facets)
  CALL OK(ALL(facets%name .EQ. Quadrangle4), "facets are Quadrangle4")
  CALL OK(ALL(facets%order .EQ. 1), "facet order is 1")
  CALL OK(ALL(facets%nsd .EQ. 3), "facet nsd is 3")
  CALL OK(SIZE(facets(1)%xij, 2) .EQ. 4, "facet 1 has 4 nodes")
  CALL OK(SIZE(facets(1)%topology) .EQ. 9, "facet 1: 9 topology entries")
  CALL OK(ALL(facets(2)%topology(9)%nptrs .EQ. [5, 6, 7, 8]), &
          "facet 2: cell is 5-6-7-8")
  CALL OK(ALL(facets(6)%topology(1)%nptrs .EQ. [3]), &
          "facet 6 starts at node 3")
END BLOCK

END PROGRAM main
