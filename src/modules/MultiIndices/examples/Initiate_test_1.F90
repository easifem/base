!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Initiate a MultiIndices_ from the order n and the dimension d

PROGRAM main
USE BaseType, ONLY: MultiIndices_
USE MultiIndices_Method, ONLY: Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: positional arguments, n comes first
BLOCK
  TYPE(MultiIndices_) :: obj

  CALL Initiate(obj, 4, 2)
  CALL OK(obj%n .EQ. 4, "positional: n")
  CALL OK(obj%d .EQ. 2, "positional: d")
END BLOCK

! Test 2: a second call replaces the values
BLOCK
  TYPE(MultiIndices_) :: obj

  CALL Initiate(obj=obj, n=4, d=2)
  CALL Initiate(obj=obj, d=3, n=0)
  CALL OK(obj%n .EQ. 0, "second call: n")
  CALL OK(obj%d .EQ. 3, "second call: d")
END BLOCK

END PROGRAM main
