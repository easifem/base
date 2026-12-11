!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: FacetMatrix of an element without facets
!
! Description:
!   A point and an empty reference element have no facets. FacetMatrix
!   returns a matrix with 0 rows and 3 columns for both.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePoint_
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: FacetMatrix
USE ReferencePoint_Method, ONLY: ReferencePoint
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: empty reference element
BLOCK
  TYPE(ReferenceElement_) :: empty
  INTEGER(I4B), ALLOCATABLE :: fm(:, :)
  fm = FacetMatrix(empty)
  CALL OK(ALL(SHAPE(fm) .EQ. [0, 3]), "empty element: shape")
END BLOCK

! Test 2: point
BLOCK
  TYPE(ReferencePoint_) :: obj
  INTEGER(I4B), ALLOCATABLE :: fm(:, :)
  obj = ReferencePoint(nsd=3)
  fm = FacetMatrix(obj)
  CALL OK(ALL(SHAPE(fm) .EQ. [0, 3]), "point: shape")
END BLOCK

END PROGRAM main
