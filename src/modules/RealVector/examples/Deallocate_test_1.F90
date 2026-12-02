!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Deallocate of RealVector_

PROGRAM main
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: I4B
USE RealVector_Method, ONLY: DEALLOCATE
USE RealVector_Method, ONLY: Initiate
USE RealVector_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(RealVector_) :: obj

! Test 1: Deallocate frees the data
BLOCK
  CALL Initiate(obj=obj, tSize=4_I4B)
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. ALLOCATED(obj%val), "Deallocate: val is freed")
  CALL OK(Size(obj) .EQ. 0, "Deallocate: Size is zero")
END BLOCK

! Test 2: Deallocate on an unallocated object does nothing
BLOCK
  CALL DEALLOCATE(obj)
  CALL OK(.NOT. ALLOCATED(obj%val), "Deallocate: unallocated object")
END BLOCK

END PROGRAM main
