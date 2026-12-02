!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Element type from a name or a reference element
!
! Description:
!   ElementType(elemName) returns the integer element type of a name
!   such as "Triangle6". ElementType(obj) returns obj%name. An unknown
!   name gives 0.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: ElementType
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of each topology
CALL OK(ElementType("Point1") .EQ. Point1, "Point1")
CALL OK(ElementType("Line3") .EQ. Line3, "Line3")
CALL OK(ElementType("Triangle6") .EQ. Triangle6, "Triangle6")
CALL OK(ElementType("Quadrangle8") .EQ. Quadrangle8, "Quadrangle8")
CALL OK(ElementType("Tetrahedron10") .EQ. Tetrahedron10, "Tetrahedron10")
CALL OK(ElementType("Hexahedron27") .EQ. Hexahedron27, "Hexahedron27")
CALL OK(ElementType("Prism15") .EQ. Prism15, "Prism15")
CALL OK(ElementType("Pyramid13") .EQ. Pyramid13, "Pyramid13")

! Test 2: unknown name
CALL OK(ElementType("Circle") .EQ. 0, "unknown name")

! Test 3: element type of a reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL OK(ElementType(obj) .EQ. Triangle3, "reference triangle")
END BLOCK

END PROGRAM main
