!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Facet elements of a reference element with GetFacetElements
!
! Description:
!   GetFacetElements fills ans with one reference element per facet.
!   The first form takes a reference element, the second form takes an
!   element type and the spatial dimension. The size of ans must be the
!   number of facets.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: GetFacetElements
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: facets of a reference triangle
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  TYPE(ReferenceElement_) :: ans(3)
  INTEGER(I4B) :: ii
  LOGICAL :: isok
  obj = ReferenceTriangle(nsd=2)
  CALL GetFacetElements(refelem=obj, ans=ans)
  isok = .TRUE.
  DO ii = 1, 3
    isok = isok .AND. ans(ii)%name .EQ. Line2 .AND. &
           ans(ii)%xiDimension .EQ. 1 .AND. ans(ii)%nsd .EQ. 2 .AND. &
           ALL(ans(ii)%entityCounts .EQ. [2, 1, 0, 0])
  END DO
  CALL OK(isok, "refelem form: all facets are Line2")
  CALL OK(ALL(ans(2)%topology(3)%nptrs .EQ. [2, 3]), &
          "refelem form: nodes of facet 2")
END BLOCK

! Test 2: facets of a Triangle6 from its element type
BLOCK
  TYPE(ReferenceElement_) :: ans(3)
  CALL GetFacetElements(elemType=Triangle6, nsd=2_I4B, ans=ans)
  CALL OK(ALL(ans(:)%name .EQ. Line3), "elemType form: facets are Line3")
  CALL OK(ALL(ans(:)%order .EQ. 2), "elemType form: order 2")
  CALL OK(ALL(ans(1)%entityCounts .EQ. [3, 1, 0, 0]), &
          "elemType form: entityCounts")
  CALL OK(SIZE(ans(1)%topology) .EQ. 4, "elemType form: topology size")
END BLOCK

END PROGRAM main
