!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Integer RandomValue over the full range of 32 bit integers
!
! Each quarter of the range gets n/4 = 2500 of the n = 10000 values on
! average, with a standard deviation of about 43. The counts are checked
! with a margin of 300.

PROGRAM main
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT32
USE RandomUtility, ONLY: RandomValue
USE Test_Method, ONLY: OK

IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10000
INTEGER(I4B), PARAMETER :: hi = INT(HUGE(1_INT32), I4B)
INTEGER(I4B), PARAMETER :: lo = -hi - 1_I4B
INTEGER(I4B), PARAMETER :: quarter = 1073741824_I4B

! Test 1: every quarter of the range gets its share of the values
BLOCK
  INTEGER(I4B) :: ii, k(n)

  DO ii = 1, n
    k(ii) = RandomValue(from=lo, to=hi)
  END DO

  CALL OK(IsShare(COUNT(k .LT. -quarter)), "first quarter")
  CALL OK(IsShare(COUNT(k .GE. -quarter .AND. k .LT. 0)), "second quarter")
  CALL OK(IsShare(COUNT(k .GE. 0 .AND. k .LT. quarter)), "third quarter")
  CALL OK(IsShare(COUNT(k .GE. quarter)), "fourth quarter")
END BLOCK

! Test 2: ranges with a single value at the ends of the full range
CALL OK(RandomValue(from=hi, to=hi) .EQ. hi, "only the largest integer")
CALL OK(RandomValue(from=lo, to=lo) .EQ. lo, "only the smallest integer")

CONTAINS

PURE FUNCTION IsShare(tsize) RESULT(ans)
  INTEGER, INTENT(IN) :: tsize
  !! number of values in a quarter of the range
  LOGICAL :: ans
  !! true if tsize is close to n / 4

  ans = ABS(tsize - n / 4) .LT. 300
END FUNCTION IsShare

END PROGRAM main
