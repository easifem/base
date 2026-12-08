!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Number of faces of an element with GetTotalFaces
!
! Description:
!   GetTotalFaces returns the number of faces (facets) of an element
!   type: the 2 end points of a line, the edges of a 2D element, and the
!   surfaces of a 3D element.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: GetTotalFaces
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one element type per topology
CALL OK(GetTotalFaces(Line3) .EQ. 2, "line")
CALL OK(GetTotalFaces(Triangle6) .EQ. 3, "triangle")
CALL OK(GetTotalFaces(Quadrangle4) .EQ. 4, "quadrangle")
CALL OK(GetTotalFaces(Tetrahedron10) .EQ. 4, "tetrahedron")
CALL OK(GetTotalFaces(Hexahedron8) .EQ. 6, "hexahedron")
CALL OK(GetTotalFaces(Prism6) .EQ. 5, "prism")
CALL OK(GetTotalFaces(Pyramid5) .EQ. 5, "pyramid")

! Test 2: unknown element type
CALL OK(GetTotalFaces(-1_I4B) .EQ. 0, "unknown element")

END PROGRAM main
