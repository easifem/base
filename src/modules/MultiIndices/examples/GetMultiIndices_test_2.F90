!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: GetMultiIndices(obj, upto), multi-indices of order up to n

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: I4B
USE MultiIndices_Method, ONLY: GetMultiIndices
USE MultiIndices_Method, ONLY: MultiIndices
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), ALLOCATABLE :: ans(:, :)

! Test 1: line, the orders 0 and 1
BLOCK
  ans = GetMultiIndices(MultiIndices(n=1, d=1), math%yes)
  CALL OK(ALL(SHAPE(ans) .EQ. [2, 3]), "n=1, d=1: shape")
  CALL OK(ALL(ans .EQ. RESHAPE([0, 0, 0, 1, 1, 0], [2, 3])), &
          "n=1, d=1: values")
END BLOCK

! Test 2: triangle, the order grows with the column
BLOCK
  ans = GetMultiIndices(MultiIndices(n=2, d=2), upto=math%yes)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 10]), "n=2, d=2: shape")
  CALL OK(ALL(SUM(ans, dim=1) .EQ. [0, 1, 1, 1, 2, 2, 2, 2, 2, 2]), &
          "n=2, d=2: sum")
  CALL OK(ALL(ans(:, 5:10) .EQ. &
              GetMultiIndices(MultiIndices(n=2, d=2))), &
          "n=2, d=2: last columns have order 2")
END BLOCK

! Test 3: upto is false, the same as GetMultiIndices(obj)
BLOCK
  ans = GetMultiIndices(MultiIndices(n=2, d=2), upto=math%no)
  CALL OK(ALL(SHAPE(ans) .EQ. [3, 6]), "false: shape")
  CALL OK(ALL(ans .EQ. GetMultiIndices(MultiIndices(n=2, d=2))), &
          "false: values")
END BLOCK

END PROGRAM main
