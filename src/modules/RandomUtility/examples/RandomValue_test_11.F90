!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Integer RandomValue for a range wider than HUGE(1_I4B)
!
! Description:
!   The range from -2000000000 to 2000000000 holds about 4E9 integers,
!   more than a 32 bit integer can count. The standard deviation of one
!   value is about 1.15E9, so for n = 10000 the standard deviation of the
!   mean is about 1.15E7. The mean is checked with a margin of 2E8.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE RandomUtility, ONLY: RandomValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 10000
INTEGER(I4B), PARAMETER :: hi = 2000000000_I4B, lo = -hi
INTEGER(I4B) :: i, k(n)
REAL(DFP) :: mu
LOGICAL(LGT) :: isok

DO i = 1, n
  k(i) = RandomValue(from=lo, to=hi)
END DO

! Test 1: the values are in the range
isok = ALL(k .GE. lo) .AND. ALL(k .LE. hi)
CALL OK(isok, "values are in [lo, hi]")

! Test 2: the lower and the upper quarter are both reached
CALL OK(ANY(k .LT. -1000000000_I4B), "lower quarter is reached")
CALL OK(ANY(k .GT. 1000000000_I4B), "upper quarter is reached")

! Test 3: the mean is close to zero
mu = SUM(REAL(k, DFP)) / n
CALL OK(ABS(mu) .LT. 2.0E+8_DFP, "mean is close to 0")

END PROGRAM main
