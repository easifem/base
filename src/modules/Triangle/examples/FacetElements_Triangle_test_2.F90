!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing FacetElements_Triangle built from an element type

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle10
USE ReferenceTriangle_Method, ONLY: FacetElements_Triangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceElement_) :: facets(3)

CALL FacetElements_Triangle(elemType=Triangle10, nsd=2_I4B, ans=facets)

! Test 1: the line topology of a cubic facet holds all four nodes.
! It is the last topology, after the four points.
BLOCK
  INTEGER(I4B) :: ii
  LOGICAL :: isok

  isok = .TRUE.
  DO ii = 1, 3
    isok = isok .AND. (SIZE(facets(ii)%topology(5)%nptrs) .EQ. 4)
  END DO
  CALL OK(isok, "each line has four nodes")

  IF (isok) THEN
    CALL OK(ALL(facets(1)%topology(5)%nptrs .EQ. [1, 2, 4, 5]), "facet 1")
    CALL OK(ALL(facets(2)%topology(5)%nptrs .EQ. [2, 3, 6, 7]), "facet 2")
    CALL OK(ALL(facets(3)%topology(5)%nptrs .EQ. [3, 1, 8, 9]), "facet 3")
  END IF
END BLOCK

END PROGRAM main
