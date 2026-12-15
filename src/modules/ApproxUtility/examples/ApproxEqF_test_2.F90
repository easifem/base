!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing that .APPROXEQF. compares all bits of the numbers

PROGRAM main
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQF.)
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: REAL64 values that have the same low 32 bits
BLOCK
  REAL(REAL64) :: a, b
  a = 1.0_REAL64
  b = 2.0_REAL64
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: 1.0 and 2.0")
  b = 0.5_REAL64
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: 1.0 and 0.5")
  b = 1.0E+10_REAL64
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: 1.0 and 1.0E+10")
END BLOCK

! Test 2: REAL64 neighbours on both sides of a power of two
BLOCK
  REAL(REAL64) :: a, b
  a = NEAREST(1.0_REAL64, -1.0_REAL64)
  b = NEAREST(1.0_REAL64, 1.0_REAL64)
  CALL OK(a.APPROXEQF.b, "APPROXEQF: neighbours of 1.0")
END BLOCK

! Test 3: positive and negative zero
BLOCK
  REAL(REAL64) :: a, b
  REAL(REAL32) :: c, d
  a = 0.0_REAL64
  b = SIGN(0.0_REAL64, -1.0_REAL64)
  CALL OK(a.APPROXEQF.b, "APPROXEQF: REAL64, 0.0 and -0.0")
  CALL OK(.NOT. (b.APPROXEQF.1.0_REAL64), "APPROXEQF: -0.0 and 1.0")
  c = 0.0_REAL32
  d = SIGN(0.0_REAL32, -1.0_REAL32)
  CALL OK(c.APPROXEQF.d, "APPROXEQF: REAL32, 0.0 and -0.0")
END BLOCK

! Test 4: REAL32 values
BLOCK
  REAL(REAL32) :: a, b
  a = 1.0_REAL32
  b = NEAREST(a, 1.0_REAL32)
  CALL OK(a.APPROXEQF.b, "APPROXEQF: REAL32, adjacent values")
  b = 2.0_REAL32
  CALL OK(.NOT. (a.APPROXEQF.b), "APPROXEQF: REAL32, 1.0 and 2.0")
END BLOCK

END PROGRAM main
