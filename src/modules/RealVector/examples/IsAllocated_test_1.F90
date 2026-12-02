!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing isAllocated and isInitiated of RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: DEALLOCATE
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: isAllocated
USE RealVector_Method, ONLY: isInitiated
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: a new object is not allocated
BLOCK
  CALL OK(.NOT. isAllocated(obj), "isAllocated: new object")
  CALL OK(.NOT. isInitiated(obj), "isInitiated: new object")
END BLOCK

! Test 2: after Initiate the object is allocated
BLOCK
  CALL Initiate(obj=obj, tSize=3_I4B)
  CALL OK(isAllocated(obj), "isAllocated: after Initiate")
  CALL OK(isInitiated(obj), "isInitiated: after Initiate")
END BLOCK

! Test 3: a zero-size object is allocated
BLOCK
  CALL Initiate(obj=obj, tSize=0_I4B)
  CALL OK(isAllocated(obj), "isAllocated: zero size")
END BLOCK

! Test 4: after Deallocate the object is not allocated
BLOCK
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. isAllocated(obj), "isAllocated: after Deallocate")
END BLOCK

END PROGRAM main
