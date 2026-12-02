!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: GetMultiIndices(obj), multi-indices of order n

PROGRAM main
USE GlobalData, ONLY: I4B
USE MultiIndices_Method, ONLY: GetMultiIndices
USE MultiIndices_Method, ONLY: MultiIndices
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), ALLOCATABLE :: ans(:, :)

! Test 1: line, each column is one multi-index
BLOCK
  ans = GetMultiIndices(MultiIndices(n=2, d=1))
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "n=2, d=1: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([0, 2, 1, 1, 2, 0], [2, 3])), &
          "n=2, d=1: values")
END BLOCK

! Test 2: triangle
BLOCK
  ans = GetMultiIndices(MultiIndices(n=2, d=2))
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 6]), "n=2, d=2: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([0, 0, 2, 0, 1, 1, 0, 2, 0, &
                                1, 0, 1, 1, 1, 0, 2, 0, 0], [3, 6])), &
          "n=2, d=2: values")
END BLOCK

! Test 3: tetrahedron, the entries of each column add to n
BLOCK
  ans = GetMultiIndices(MultiIndices(n=4, d=3))
  CALL OK(ALL(SHAPE(ans) .EQ. [4, 35]), "n=4, d=3: shape")
  CALL OK(ALL(SUM(ans, dim=1) .EQ. 4), "n=4, d=3: sum")
  CALL OK(ALL(ans .GE. 0), "n=4, d=3: not negative")
END BLOCK

! Test 4: order 0
BLOCK
  ans = GetMultiIndices(MultiIndices(n=0, d=2))
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 1]), "n=0, d=2: shape")
  CALL OK(ALL(ans .EQ. 0), "n=0, d=2: values")
END BLOCK

! Test 5: point
BLOCK
  ans = GetMultiIndices(MultiIndices(n=3, d=0))
  CALL OK(ALL(SHAPE(ans) .EQ. [1, 1]), "n=3, d=0: shape")
  CALL OK(ans(1, 1) .EQ. 3, "n=3, d=0: value")
END BLOCK

END PROGRAM main
