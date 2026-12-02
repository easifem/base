!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Facet topology of an element with GetFacetTopology
!
! Description:
!   GetFacetTopology fills ans with the topology of each facet of an
!   element. nptrs are the node numbers of the element; each facet gets
!   the node numbers of its own nodes. The size of ans must be the
!   number of facets.

PROGRAM main
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: GetFacetTopology
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: edges of a Triangle3 with global node numbers
BLOCK
  TYPE(ReferenceTopology_) :: ans(3)
  CALL GetFacetTopology(elemType=Triangle3, nptrs=[10, 20, 30], ans=ans)
  CALL OK(ALL(ans(:)%name .EQ. Line2), "Triangle3: facets are Line2")
  CALL OK(ALL(ans(:)%xiDimension .EQ. 1), "Triangle3: xi dimension 1")
  CALL OK(ALL(ans(1)%nptrs .EQ. [10, 20]) .AND. &
          ALL(ans(2)%nptrs .EQ. [20, 30]) .AND. &
          ALL(ans(3)%nptrs .EQ. [30, 10]), "Triangle3: node numbers")
END BLOCK

! Test 2: edges of a Triangle6 carry the mid nodes
BLOCK
  TYPE(ReferenceTopology_) :: ans(3)
  CALL GetFacetTopology(elemType=Triangle6, &
                        nptrs=[11, 12, 13, 14, 15, 16], ans=ans)
  CALL OK(ALL(ans(:)%name .EQ. Line3), "Triangle6: facets are Line3")
  CALL OK(ALL(ans(1)%nptrs .EQ. [11, 12, 14]), "Triangle6: facet 1")
END BLOCK

END PROGRAM main
