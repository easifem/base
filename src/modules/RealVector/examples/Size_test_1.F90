!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Size of RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: Size of an unallocated object is zero
BLOCK
  CALL OK(Size(obj) .EQ. 0, "Size: unallocated")
END BLOCK

! Test 2: Size is the number of entries
BLOCK
  CALL Initiate(obj=obj, tSize=5_I4B)
  CALL OK(Size(obj) .EQ. 5, "Size: allocated")
END BLOCK

! Test 3: Size with Dims gives the same value
BLOCK
  CALL OK(Size(obj, 1_I4B) .EQ. 5, "Size: Dims=1")
END BLOCK

! Test 4: Size counts entries when the lower bound is not 1
BLOCK
  CALL Initiate(obj=obj, a=-1_I4B, b=2_I4B)
  CALL OK(Size(obj) .EQ. 4, "Size: lower bound -1")
END BLOCK

END PROGRAM main
