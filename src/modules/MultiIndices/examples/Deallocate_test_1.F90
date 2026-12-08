!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Deallocate sets n and d of a MultiIndices_ to 0

PROGRAM main
USE BaseType, ONLY: MultiIndices_
USE MultiIndices_Method, ONLY: DEALLOCATE
USE MultiIndices_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(MultiIndices_) :: obj

! Test 1: after Initiate
BLOCK
  CALL Initiate(obj, n=4, d=2)
  CALL DEALLOCATE (obj)
  CALL OK(obj%n .EQ. 0, "n is 0")
  CALL OK(obj%d .EQ. 0, "d is 0")
END BLOCK

! Test 2: the object can be used again
BLOCK
  CALL Initiate(obj, n=1, d=3)
  CALL OK(obj%n .EQ. 1, "used again: n")
  CALL OK(obj%d .EQ. 3, "used again: d")
END BLOCK

END PROGRAM main
