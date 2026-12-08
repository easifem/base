!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: TotalNodesInElement_Point is 1 for a point and 0 otherwise

PROGRAM main
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Triangle3
USE ReferencePoint_Method, ONLY: TotalNodesInElement_Point
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: point
BLOCK
  CALL OK(TotalNodesInElement_Point(Point) .EQ. 1, "Point: 1 node")
  CALL OK(TotalNodesInElement_Point(Point1) .EQ. 1, "Point1: 1 node")
END BLOCK

! Test 2: other elements
BLOCK
  CALL OK(TotalNodesInElement_Point(Line2) .EQ. 0, "Line2: 0")
  CALL OK(TotalNodesInElement_Point(Triangle3) .EQ. 0, "Triangle3: 0")
  CALL OK(TotalNodesInElement_Point(-1) .EQ. 0, "unknown: 0")
END BLOCK

END PROGRAM main
