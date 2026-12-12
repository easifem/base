!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Testing the tolerance of .APPROXLE. and .APPROXGE.

PROGRAM main
USE ApproxUtility, ONLY: OPERATOR(.APPROXGE.)
USE ApproxUtility, ONLY: OPERATOR(.APPROXLE.)
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: REAL64, the tolerance is 1.0E-10
BLOCK
  REAL(REAL64) :: a, b
  a = 0.0_REAL64
  b = 1.0E-11_REAL64
  CALL OK(b.APPROXLE.a, "APPROXLE: larger by 1.0E-11")
  CALL OK(a.APPROXGE.b, "APPROXGE: smaller by 1.0E-11")
  b = 1.0E-9_REAL64
  CALL OK(.NOT. (b.APPROXLE.a), "APPROXLE: larger by 1.0E-9")
  CALL OK(.NOT. (a.APPROXGE.b), "APPROXGE: smaller by 1.0E-9")
END BLOCK

! Test 2: REAL32, the tolerance is 1.0E-6
BLOCK
  REAL(REAL32) :: a, b
  a = 1.0_REAL32
  b = NEAREST(a, 1.0_REAL32)
  CALL OK(b.APPROXLE.a, "APPROXLE: REAL32, adjacent values")
  CALL OK(a.APPROXGE.b, "APPROXGE: REAL32, adjacent values")
  b = 1.0001_REAL32
  CALL OK(.NOT. (b.APPROXLE.a), "APPROXLE: REAL32, larger by 1.0E-4")
  CALL OK(.NOT. (a.APPROXGE.b), "APPROXGE: REAL32, smaller by 1.0E-4")
END BLOCK

END PROGRAM main
