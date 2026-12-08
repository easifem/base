!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing that odd_random_integer gives odd random integers

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE Hashing32, ONLY: odd_random_integer
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT32) :: vals(200)
INTEGER(I4B) :: ii

DO ii = 1, SIZE(vals)
  CALL odd_random_integer(vals(ii))
END DO

! Test 1: all values are odd
BLOCK
  CALL OK(ALL(BTEST(vals, 0)), "odd_random_integer: values are odd")
END BLOCK

! Test 2: the values are not all the same
BLOCK
  CALL OK(ANY(vals .NE. vals(1)), "odd_random_integer: values differ")
END BLOCK

! Test 3: the values have both signs
BLOCK
  CALL OK(ANY(vals .LT. 0) .AND. ANY(vals .GT. 0), &
          "odd_random_integer: values have both signs")
END BLOCK

END PROGRAM main
