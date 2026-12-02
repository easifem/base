!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Size(obj, upto), number of multi-indices of order up to n

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE MultiIndices_Method, ONLY: MultiIndices
USE MultiIndices_Method, ONLY: Size
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: upto is true, the sum over the orders 0 to n
BLOCK
  CALL OK(Size(MultiIndices(n=3, d=1), math%yes) .EQ. 10, "n=3, d=1")
  CALL OK(Size(MultiIndices(n=2, d=2), upto=math%yes) .EQ. 10, "n=2, d=2")
  CALL OK(Size(MultiIndices(n=0, d=3), upto=math%yes) .EQ. 1, "n=0, d=3")
END BLOCK

! Test 2: upto is false, the same as Size(obj)
BLOCK
  CALL OK(Size(MultiIndices(n=3, d=1), math%no) .EQ. 4, "false: n=3, d=1")
  CALL OK(Size(MultiIndices(n=2, d=2), upto=math%no) .EQ. &
          Size(MultiIndices(n=2, d=2)), "false: n=2, d=2")
END BLOCK

END PROGRAM main
