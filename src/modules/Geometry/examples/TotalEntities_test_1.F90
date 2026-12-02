!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Number of entities of an element with TotalEntities
!
! Description:
!   TotalEntities returns [nodes, edges, faces, cells] of an element
!   type. The first entry counts all nodes, also the high order ones.
!   An unknown element type gives zeros.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: TotalEntities
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one element type per topology
CALL OK(ALL(TotalEntities(Line2) .EQ. [2, 1, 0, 0]), "Line2")
CALL OK(ALL(TotalEntities(Triangle6) .EQ. [6, 3, 1, 0]), "Triangle6")
CALL OK(ALL(TotalEntities(Quadrangle4) .EQ. [4, 4, 1, 0]), "Quadrangle4")
CALL OK(ALL(TotalEntities(Tetrahedron4) .EQ. [4, 6, 4, 1]), &
        "Tetrahedron4")
CALL OK(ALL(TotalEntities(Hexahedron27) .EQ. [27, 12, 6, 1]), &
        "Hexahedron27")

! Test 2: unknown element type
CALL OK(ALL(TotalEntities(-1_I4B) .EQ. 0), "unknown element")

END PROGRAM main
