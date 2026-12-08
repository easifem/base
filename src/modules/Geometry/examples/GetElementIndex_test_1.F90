!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Index of the element topology with GetElementIndex
!
! Description:
!   GetElementIndex maps an element type to the index of its topology:
!   point 1, line 2, triangle 3, quadrangle 4, tetrahedron 5,
!   hexahedron 6, prism 7, pyramid 8. An unknown type gives 0.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: GetElementIndex
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one element type per topology
CALL OK(GetElementIndex(Point1) .EQ. 1, "point")
CALL OK(GetElementIndex(Line2) .EQ. 2, "line")
CALL OK(GetElementIndex(Triangle3) .EQ. 3, "triangle")
CALL OK(GetElementIndex(Quadrangle9) .EQ. 4, "quadrangle, order 2")
CALL OK(GetElementIndex(Tetrahedron10) .EQ. 5, "tetrahedron, order 2")
CALL OK(GetElementIndex(Hexahedron27) .EQ. 6, "hexahedron, order 2")
CALL OK(GetElementIndex(Prism6) .EQ. 7, "prism")
CALL OK(GetElementIndex(Pyramid5) .EQ. 8, "pyramid")

! Test 2: unknown element type
CALL OK(GetElementIndex(-1_I4B) .EQ. 0, "unknown element")

END PROGRAM main
