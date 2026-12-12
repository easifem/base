!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing GetMultiIndices for a large order

PROGRAM main
USE GlobalData, ONLY: I4B
USE IntegerUtility, ONLY: GetMultiIndices
USE IntegerUtility, ONLY: SIZE
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 12 in 4 entries has 455 tuples
BLOCK
  INTEGER(I4B), ALLOCATABLE :: ans(:, :)
  ans = GetMultiIndices(12_I4B, 3_I4B)
  CALL OK(SIZE(ans, 2) .EQ. 455_I4B, "GetMultiIndices(12, 3): 455 columns")
  CALL OK(ALL(SUM(ans, 1) .EQ. 12_I4B), "each column sums to n")
  CALL OK(ALL(ans(:, 1) .EQ. [0_I4B, 0_I4B, 0_I4B, 12_I4B]), &
          "first column")
  CALL OK(ALL(ans(:, SIZE(ans, 2)) .EQ. [12_I4B, 0_I4B, 0_I4B, 0_I4B]), &
          "last column")
END BLOCK

END PROGRAM main
