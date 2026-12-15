!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Testing .APPROXEQF. for NaN and Infinity

PROGRAM main
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_POSITIVE_INF
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_QUIET_NAN
USE, INTRINSIC :: IEEE_ARITHMETIC, ONLY: IEEE_VALUE
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQF.)
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: REAL32 values
BLOCK
  REAL(REAL32) :: nan, inf, big
  nan = IEEE_VALUE(nan, IEEE_QUIET_NAN)
  inf = IEEE_VALUE(inf, IEEE_POSITIVE_INF)
  big = HUGE(big)
  CALL OK(.NOT. (nan.APPROXEQF.nan), "REAL32, NaN and NaN")
  CALL OK(.NOT. (nan.APPROXEQF.inf), "REAL32, NaN and Infinity")
  CALL OK(.NOT. (inf.APPROXEQF.big), "REAL32, Infinity and HUGE")
  CALL OK(inf.APPROXEQF.inf, "REAL32, Infinity and Infinity")
  CALL OK(.NOT. (inf.APPROXEQF. (-inf)), "REAL32, opposite Infinity")
  CALL OK(big.APPROXEQF.NEAREST(big, -1.0_REAL32), "REAL32, near HUGE")
END BLOCK

! Test 2: REAL64 values
BLOCK
  REAL(REAL64) :: nan, inf, big
  nan = IEEE_VALUE(nan, IEEE_QUIET_NAN)
  inf = IEEE_VALUE(inf, IEEE_POSITIVE_INF)
  big = HUGE(big)
  CALL OK(.NOT. (nan.APPROXEQF.nan), "REAL64, NaN and NaN")
  CALL OK(.NOT. (nan.APPROXEQF.inf), "REAL64, NaN and Infinity")
  CALL OK(.NOT. (inf.APPROXEQF.big), "REAL64, Infinity and HUGE")
  CALL OK(inf.APPROXEQF.inf, "REAL64, Infinity and Infinity")
  CALL OK(.NOT. (inf.APPROXEQF. (-inf)), "REAL64, opposite Infinity")
  CALL OK(big.APPROXEQF.NEAREST(big, -1.0_REAL64), "REAL64, near HUGE")
END BLOCK

END PROGRAM main
