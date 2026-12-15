!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing Binom for large n and k

PROGRAM main
USE BinomUtility, ONLY: Binom
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(REAL32), PARAMETER :: one32 = 1.0_REAL32
REAL(REAL64), PARAMETER :: one64 = 1.0_REAL64

! Test 1: C(n,n) = 1, REAL64
BLOCK
  REAL(REAL64) :: ans(3)
  ans(1) = Binom(1100_INT16, 1100_INT16, one64)
  ans(2) = Binom(1100_INT32, 1100_INT32, one64)
  ans(3) = Binom(1100_INT64, 1100_INT64, one64)
  CALL OK(ALL(ABS(ans - one64) .LE. 0.0_REAL64), "REAL64: C(1100,1100)")
END BLOCK

! Test 2: C(n,n) = 1, REAL32
BLOCK
  REAL(REAL32) :: ans(3)
  ans(1) = Binom(140_INT16, 140_INT16, one32)
  ans(2) = Binom(140_INT32, 140_INT32, one32)
  ans(3) = Binom(140_INT64, 140_INT64, one32)
  CALL OK(ALL(ABS(ans - one32) .LE. 0.0_REAL32), "REAL32: C(140,140)")
END BLOCK

! Test 3: the result is 0 for k greater than n
BLOCK
  REAL(REAL64) :: ans(3)
  ans(1) = Binom(1100_INT16, 1101_INT16, one64)
  ans(2) = Binom(1100_INT32, 1101_INT32, one64)
  ans(3) = Binom(1100_INT64, HUGE(1_INT64), one64)
  CALL OK(ALL(ABS(ans) .LE. 0.0_REAL64), "C(1100,k) = 0 for k > 1100")
END BLOCK

! Test 4: symmetry C(n,k) = C(n,n-k)
BLOCK
  REAL(REAL64) :: a, b
  a = Binom(1100_INT32, 1098_INT32, one64)
  CALL OK(ABS(a - 604450.0_REAL64) .LE. 0.0_REAL64, "C(1100,1098)")
  a = Binom(127_INT8, 125_INT8, one64)
  b = Binom(127_INT8, 2_INT8, one64)
  CALL OK(ABS(a - b) .LE. 0.0_REAL64, "C(127,125) = C(127,2)")
END BLOCK

! Test 5: a large k takes no time when n - k is small
BLOCK
  REAL(REAL64) :: a
  a = Binom(HUGE(1_INT32), HUGE(1_INT32) - 1_INT32, one64)
  CALL OK(ABS(a - REAL(HUGE(1_INT32), REAL64)) .LE. 0.0_REAL64, &
          "C(n,n-1) = n for the largest INT32")
END BLOCK

! Test 6: negative n has no symmetry, C(-1,3) = -1
BLOCK
  REAL(REAL64) :: a
  a = Binom(-1_INT32, 3_INT32, one64)
  CALL OK(ABS(a + one64) .LE. 0.0_REAL64, "C(-1,3) = -1")
END BLOCK

END PROGRAM main
