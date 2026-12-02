!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Number of edges of an element with GetTotalEdges
!
! Description:
!   GetTotalEdges returns the number of edges of an element type. A line
!   has no edges in this count: its cell is the line itself.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: GetTotalEdges
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one element type per topology
CALL OK(GetTotalEdges(Line2) .EQ. 0, "line")
CALL OK(GetTotalEdges(Triangle3) .EQ. 3, "triangle")
CALL OK(GetTotalEdges(Quadrangle8) .EQ. 4, "quadrangle")
CALL OK(GetTotalEdges(Tetrahedron4) .EQ. 6, "tetrahedron")
CALL OK(GetTotalEdges(Hexahedron8) .EQ. 12, "hexahedron")
CALL OK(GetTotalEdges(Prism6) .EQ. 9, "prism")
CALL OK(GetTotalEdges(Pyramid5) .EQ. 8, "pyramid")

! Test 2: unknown element type
CALL OK(GetTotalEdges(-1_I4B) .EQ. 0, "unknown element")

END PROGRAM main
