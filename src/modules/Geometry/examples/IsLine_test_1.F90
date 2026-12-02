!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a line element with IsLine
!
! Description:
!   IsLine is true for line element types. The second form checks
!   obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Line6
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: IsLine
USE ReferenceLine_Method, ONLY: ReferenceLine
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: line element types
CALL OK(IsLine(Line2), "Line2")
CALL OK(IsLine(Line6), "Line6")

! Test 2: other element types
CALL OK(.NOT. IsLine(Point1), "Point1 is not a line")
CALL OK(.NOT. IsLine(Triangle3), "Triangle3 is not a line")

! Test 3: reference element
BLOCK
  TYPE(ReferenceLine_) :: obj
  obj = ReferenceLine(nsd=1)
  CALL OK(IsLine(obj), "reference line")
END BLOCK

END PROGRAM main
