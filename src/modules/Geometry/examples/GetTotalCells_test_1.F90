!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Number of cells of an element with GetTotalCells
!
! Description:
!   GetTotalCells returns the number of cells of an element. Every
!   element is one cell, so the result is 1 for any element type.

PROGRAM main
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: GetTotalCells
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: every element is one cell
CALL OK(GetTotalCells(Line2) .EQ. 1, "line")
CALL OK(GetTotalCells(Triangle3) .EQ. 1, "triangle")
CALL OK(GetTotalCells(Hexahedron8) .EQ. 1, "hexahedron")

END PROGRAM main
