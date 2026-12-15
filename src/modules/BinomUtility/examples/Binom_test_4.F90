!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing that Binom is zero for negative k

PROGRAM main
USE BinomUtility, ONLY: Binom
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(REAL32), PARAMETER :: one32 = 1.0_REAL32
REAL(REAL64), PARAMETER :: one64 = 1.0_REAL64

! Test 1: REAL64, all integer kinds
BLOCK
  REAL(REAL64) :: ans(4)
  ans(1) = Binom(4_INT8, -1_INT8, one64)
  ans(2) = Binom(4_INT16, -1_INT16, one64)
  ans(3) = Binom(4_INT32, -1_INT32, one64)
  ans(4) = Binom(4_INT64, -1_INT64, one64)
  CALL OK(ALL(ABS(ans) .LE. 0.0_REAL64), "REAL64: C(4,-1) = 0")
END BLOCK

! Test 2: REAL32, all integer kinds
BLOCK
  REAL(REAL32) :: ans(4)
  ans(1) = Binom(4_INT8, -1_INT8, one32)
  ans(2) = Binom(4_INT16, -1_INT16, one32)
  ans(3) = Binom(4_INT32, -1_INT32, one32)
  ans(4) = Binom(4_INT64, -1_INT64, one32)
  CALL OK(ALL(ABS(ans) .LE. 0.0_REAL32), "REAL32: C(4,-1) = 0")
END BLOCK

! Test 3: k = 0 and the largest INT8 value of k
CALL OK(INT(Binom(4_INT32, 0_INT32, one64)) .EQ. 1, "C(4,0) = 1")
CALL OK(INT(Binom(127_INT8, 127_INT8, one64)) .GE. 0, &
        "C(127,127): the loop ends")

END PROGRAM main
