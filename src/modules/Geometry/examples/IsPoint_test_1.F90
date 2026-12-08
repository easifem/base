!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a point element with IsPoint
!
! Description:
!   IsPoint is true only for Point1. The second form checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE ReferenceElement_Method, ONLY: IsPoint
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types
CALL OK(IsPoint(Point1), "Point1")
CALL OK(.NOT. IsPoint(Line2), "Line2 is not a point")

! Test 2: reference element
BLOCK
  TYPE(ReferenceLine_) :: obj
  obj = ReferenceLine(nsd=1)
  CALL OK(.NOT. IsPoint(obj), "reference line is not a point")
END BLOCK

END PROGRAM main
