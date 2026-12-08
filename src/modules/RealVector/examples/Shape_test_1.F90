!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Shape of RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Shape
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj
INTEGER(I4B) :: s(1)

! Test 1: Shape of an unallocated object is [0]
BLOCK
  s = Shape(obj)
  CALL OK(s(1) .EQ. 0, "Shape: unallocated")
END BLOCK

! Test 2: Shape of an allocated object is [n]
BLOCK
  CALL Initiate(obj=obj, tSize=4_I4B)
  s = Shape(obj)
  CALL OK(s(1) .EQ. 4, "Shape: allocated")
END BLOCK

END PROGRAM main
