!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Name of an element type with ElementName
!
! Description:
!   ElementName(elemType) returns the name of an element type, such as
!   "Triangle6". ElementName(obj) returns the name of obj%name. An
!   unknown element type gives "NONE".

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: ElementName
USE ReferenceElement_Method, ONLY: ElementType
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: names of each topology
CALL OK(ElementName(Line3) .EQ. "Line3", "Line3")
CALL OK(ElementName(Triangle6) .EQ. "Triangle6", "Triangle6")
CALL OK(ElementName(Quadrangle9) .EQ. "Quadrangle9", "Quadrangle9")
CALL OK(ElementName(Tetrahedron4) .EQ. "Tetrahedron4", "Tetrahedron4")
CALL OK(ElementName(Hexahedron8) .EQ. "Hexahedron8", "Hexahedron8")
CALL OK(ElementName(Prism6) .EQ. "Prism6", "Prism6")
CALL OK(ElementName(Pyramid5) .EQ. "Pyramid5", "Pyramid5")

! Test 2: ElementType inverts ElementName
CALL OK(ElementType(ElementName(Triangle6)) .EQ. Triangle6, &
        "ElementType(ElementName(Triangle6))")

! Test 3: unknown element type
CALL OK(ElementName(-1_I4B) .EQ. "NONE", "unknown element")

! Test 4: name of a reference element
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=2)
  CALL OK(ElementName(obj) .EQ. "Quadrangle4", "reference quadrangle")
END BLOCK

END PROGRAM main
