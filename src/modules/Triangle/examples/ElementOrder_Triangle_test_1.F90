!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing ElementOrder_Triangle for high order and unknown types

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Triangle18
USE GlobalData, ONLY: Triangle21b
USE GlobalData, ONLY: Triangle28
USE GlobalData, ONLY: Triangle66
USE ReferenceTriangle_Method, ONLY: ElementOrder_Triangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: an unknown type has order 0
BLOCK
  CALL OK(ElementOrder_Triangle(-1_I4B) .EQ. 0, "unknown type gives 0")
END BLOCK

! Test 2: types of order 6 and more
BLOCK
  CALL OK(ElementOrder_Triangle(Triangle18) .EQ. 6, "order of Triangle18")
  CALL OK(ElementOrder_Triangle(Triangle28) .EQ. 6, "order of Triangle28")
  CALL OK(ElementOrder_Triangle(Triangle21b) .EQ. 7, "order of Triangle21b")
  CALL OK(ElementOrder_Triangle(Triangle66) .EQ. 10, "order of Triangle66")
END BLOCK

END PROGRAM main
