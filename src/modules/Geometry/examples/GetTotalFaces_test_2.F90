!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Number of faces of a point with GetTotalFaces
!
! Description:
!   A point has no faces. A line has two, its end points.

PROGRAM main
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE ReferenceElement_Method, ONLY: GetTotalFaces
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL OK(GetTotalFaces(Point1) .EQ. 0, "point")
CALL OK(GetTotalFaces(Line2) .EQ. 2, "line")

END PROGRAM main
