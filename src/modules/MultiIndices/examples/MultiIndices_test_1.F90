!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: MultiIndices(n, d), function returning a MultiIndices_

PROGRAM main
USE BaseType, ONLY: MultiIndices_
USE MultiIndices_Method, ONLY: MultiIndices
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: positional arguments, n comes first
BLOCK
  TYPE(MultiIndices_) :: obj

  obj = MultiIndices(4, 2)
  CALL OK(obj%n .EQ. 4, "positional: n")
  CALL OK(obj%d .EQ. 2, "positional: d")
END BLOCK

! Test 2: keyword arguments
BLOCK
  TYPE(MultiIndices_) :: obj

  obj = MultiIndices(d=3, n=1)
  CALL OK(obj%n .EQ. 1, "keyword: n")
  CALL OK(obj%d .EQ. 3, "keyword: d")
END BLOCK

END PROGRAM main
