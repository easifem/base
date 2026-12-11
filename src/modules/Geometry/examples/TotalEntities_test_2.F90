!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Entities of a point with TotalEntities
!
! Description:
!   A point has 1 node and no edges, faces or cells. A line has 2 nodes
!   and 1 edge.

PROGRAM main
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE ReferenceElement_Method, ONLY: TotalEntities
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL OK(ALL(TotalEntities(Point1) .EQ. [1, 0, 0, 0]), "Point1")
CALL OK(ALL(TotalEntities(Line2) .EQ. [2, 1, 0, 0]), "Line2")

END PROGRAM main
