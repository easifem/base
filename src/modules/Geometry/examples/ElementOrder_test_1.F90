!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Order of an element with ElementOrder and .order.
!
! Description:
!   ElementOrder(elemType) returns the polynomial order of an element
!   type. ElementOrder(refelem) returns refelem%order. The operator
!   .order. accepts both. A point and an unknown type give 0.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Line4
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle10
USE ReferenceElement_Method, ONLY: ElementOrder
USE ReferenceElement_Method, ONLY: OPERATOR(.order.)
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types
CALL OK(ElementOrder(Line4) .EQ. 3, "Line4")
CALL OK(ElementOrder(Triangle10) .EQ. 3, "Triangle10")
CALL OK(ElementOrder(Quadrangle9) .EQ. 2, "Quadrangle9")
CALL OK(ElementOrder(Tetrahedron4) .EQ. 1, "Tetrahedron4")
CALL OK(ElementOrder(Hexahedron27) .EQ. 2, "Hexahedron27")

! Test 2: point and unknown type
CALL OK(ElementOrder(Point1) .EQ. 0, "Point1")
CALL OK(ElementOrder(-1_I4B) .EQ. 0, "unknown element")

! Test 3: operator .order.
CALL OK((.order.Quadrangle9) .EQ. 2, ".order. element type")

! Test 4: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL OK(ElementOrder(obj) .EQ. 1, "reference triangle")
  CALL OK((.order.obj) .EQ. 1, ".order. reference triangle")
END BLOCK

END PROGRAM main
