!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Facet matrix of a reference element with FacetMatrix
!
! Description:
!   FacetMatrix returns one row per facet of a reference element.
!   Column 1 is the element type of the facet, column 2 its xi
!   dimension, column 3 its number of nodes, and the next columns its
!   local node numbers.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Line2
USE ReferenceElement_Method, ONLY: FacetMatrix
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTriangle_) :: obj
INTEGER(I4B), ALLOCATABLE :: fm(:, :)

obj = ReferenceTriangle(nsd=2)
fm = FacetMatrix(obj)

! Test 1: shape is (number of facets, 3 + max nodes per facet)
CALL OK(ALL(SHAPE(fm) .EQ. [3, 5]), "shape")

! Test 2: every facet is a Line2 with 2 nodes
CALL OK(ALL(fm(:, 1) .EQ. Line2), "column 1: element type")
CALL OK(ALL(fm(:, 2) .EQ. 1), "column 2: xi dimension")
CALL OK(ALL(fm(:, 3) .EQ. 2), "column 3: number of nodes")

! Test 3: node numbers of the facets
CALL OK(ALL(fm(1, 4:5) .EQ. [1, 2]) .AND. &
        ALL(fm(2, 4:5) .EQ. [2, 3]) .AND. &
        ALL(fm(3, 4:5) .EQ. [3, 1]), "columns 4:5: node numbers")

END PROGRAM main
