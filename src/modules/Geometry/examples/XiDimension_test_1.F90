!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Dimension of the reference space with XiDimension
!
! Description:
!   XiDimension(elemType) returns 0 for a point, 1 for a line, 2 for a
!   triangle or quadrangle and 3 for a 3D element. XiDimension(obj)
!   returns obj%xiDimension.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: XiDimension
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types
CALL OK(XiDimension(Point1) .EQ. 0, "Point1")
CALL OK(XiDimension(Line2) .EQ. 1, "Line2")
CALL OK(XiDimension(Triangle3) .EQ. 2, "Triangle3")
CALL OK(XiDimension(Quadrangle4) .EQ. 2, "Quadrangle4")
CALL OK(XiDimension(Tetrahedron4) .EQ. 3, "Tetrahedron4")
CALL OK(XiDimension(Hexahedron8) .EQ. 3, "Hexahedron8")
CALL OK(XiDimension(Prism6) .EQ. 3, "Prism6")
CALL OK(XiDimension(Pyramid5) .EQ. 3, "Pyramid5")
CALL OK(XiDimension(-1_I4B) .EQ. 0, "unknown element")

! Test 2: reference element
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=3)
  CALL OK(XiDimension(obj) .EQ. 2, "reference quadrangle")
END BLOCK

END PROGRAM main
