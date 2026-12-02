!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Size(obj), number of multi-indices of order n

PROGRAM main
USE MultiIndices_Method, ONLY: MultiIndices
USE MultiIndices_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: line, n + 1
BLOCK
  CALL OK(Size(MultiIndices(n=0, d=1)) .EQ. 1, "n=0, d=1")
  CALL OK(Size(MultiIndices(n=3, d=1)) .EQ. 4, "n=3, d=1")
END BLOCK

! Test 2: triangle, (n + 1) * (n + 2) / 2
BLOCK
  CALL OK(Size(MultiIndices(n=0, d=2)) .EQ. 1, "n=0, d=2")
  CALL OK(Size(MultiIndices(n=2, d=2)) .EQ. 6, "n=2, d=2")
  CALL OK(Size(MultiIndices(n=5, d=2)) .EQ. 21, "n=5, d=2")
END BLOCK

! Test 3: tetrahedron, (n + 1) * (n + 2) * (n + 3) / 6
BLOCK
  CALL OK(Size(MultiIndices(n=1, d=3)) .EQ. 4, "n=1, d=3")
  CALL OK(Size(MultiIndices(n=4, d=3)) .EQ. 35, "n=4, d=3")
END BLOCK

! Test 4: point, always 1
BLOCK
  CALL OK(Size(MultiIndices(n=3, d=0)) .EQ. 1, "n=3, d=0")
END BLOCK

END PROGRAM main
