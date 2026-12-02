!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing FacetElements_Hexahedron built from a reference element

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Quadrangle4
USE ReferenceHexahedron_Method, ONLY: FacetElements_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceHexahedron_) :: ref

ref = ReferenceHexahedron(nsd=3_I4B)

! Test 1: all six facets of the linear reference element
BLOCK
  TYPE(ReferenceElement_) :: facets(6)

  CALL FacetElements_Hexahedron(refelem=ref, ans=facets)
  CALL OK(ALL(facets%name .EQ. Quadrangle4), "facets are Quadrangle4")
  CALL OK(ALL(facets%order .EQ. 1), "facet order is 1")
  CALL OK(ALL(facets%nsd .EQ. 3), "facet nsd is 3")
  CALL OK(ALL(facets%xiDimension .EQ. 2), "facets are 2D")
  CALL OK(ALL(facets(1)%entityCounts .EQ. [4, 4, 1, 0]), &
          "facet 1: entity counts")
  CALL OK(ALL(facets(1)%topology(9)%nptrs .EQ. [1, 4, 3, 2]), &
          "facet 1: cell is 1-4-3-2")
  CALL OK(ALL(facets(5)%topology(9)%nptrs .EQ. [1, 2, 6, 5]), &
          "facet 5: cell is 1-2-6-5")
  CALL OK(ALL(facets(6)%topology(9)%nptrs .EQ. [3, 4, 8, 7]), &
          "facet 6: cell is 3-4-8-7")
END BLOCK

END PROGRAM main
