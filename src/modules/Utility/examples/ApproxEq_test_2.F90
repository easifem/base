!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing the tolerance of .APPROXEQ., .APPROXEQA., .APPROXEQR.

PROGRAM main
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQ.)
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQA.)
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQR.)
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: REAL64, the absolute tolerance is 1.0E-10
BLOCK
  REAL(REAL64) :: a, b
  a = 0.0_REAL64
  b = 1.0E-16_REAL64
  CALL OK(a.APPROXEQ.b, "APPROXEQ: difference 1.0E-16")
  b = 1.0E-11_REAL64
  CALL OK(a.APPROXEQ.b, "APPROXEQ: difference 1.0E-11")
  CALL OK(a.APPROXEQA.b, "APPROXEQA: difference 1.0E-11")
  b = 1.0E-9_REAL64
  CALL OK(.NOT. (a.APPROXEQ.b), "APPROXEQ: difference 1.0E-9")
END BLOCK

! Test 2: REAL64, rounding errors do not matter
BLOCK
  REAL(REAL64) :: a, b
  a = 0.1_REAL64
  a = a + 0.2_REAL64
  b = 0.3_REAL64
  CALL OK(a.APPROXEQ.b, "APPROXEQ: 0.1 + 0.2 and 0.3")
END BLOCK

! Test 3: REAL32, the absolute tolerance is 1.0E-6
BLOCK
  REAL(REAL32) :: a, b
  a = 1.0_REAL32
  b = NEAREST(a, 1.0_REAL32)
  CALL OK(a.APPROXEQ.b, "APPROXEQ: REAL32, adjacent values")
  b = 1.0001_REAL32
  CALL OK(.NOT. (a.APPROXEQ.b), "APPROXEQ: REAL32, difference 1.0E-4")
END BLOCK

! Test 4: .APPROXEQR. scales the tolerance with the larger value
BLOCK
  REAL(REAL64) :: a, b
  a = 1.0E+10_REAL64
  b = NEAREST(a, 1.0_REAL64)
  CALL OK(a.APPROXEQR.b, "APPROXEQR: adjacent large values")
  b = a + 1.0E-3_REAL64
  CALL OK(.NOT. (a.APPROXEQR.b), "APPROXEQR: large values differ")
  a = 0.0_REAL64
  b = 1.0E-16_REAL64
  CALL OK(a.APPROXEQR.b, "APPROXEQR: zero and 1.0E-16")
  b = 1.0E-14_REAL64
  CALL OK(.NOT. (a.APPROXEQR.b), "APPROXEQR: zero and 1.0E-14")
END BLOCK

! Test 5: .APPROXEQR. for REAL32
BLOCK
  REAL(REAL32) :: a, b
  a = 1.0E+10_REAL32
  b = NEAREST(a, 1.0_REAL32)
  CALL OK(a.APPROXEQR.b, "APPROXEQR: REAL32, adjacent values")
  b = 1.0001E+10_REAL32
  CALL OK(.NOT. (a.APPROXEQR.b), "APPROXEQR: REAL32, values differ")
END BLOCK

END PROGRAM main
