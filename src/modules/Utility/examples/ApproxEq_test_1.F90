!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing the operators .APPROXEQ., .APPROXEQA. and .APPROXEQR.

PROGRAM main
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQ.)
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQA.)
USE ApproxUtility, ONLY: OPERATOR(.APPROXEQR.)
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: one = 1.0_DFP
REAL(DFP), PARAMETER :: tinyDiff = 1.0E-16_DFP
REAL(DFP), PARAMETER :: big = 1.0E+10_DFP

! Test 1: .APPROXEQ. for equal and clearly different values
BLOCK
  REAL(DFP) :: a, b
  a = one
  b = one
  CALL OK(a.APPROXEQ.b, "APPROXEQ: equal values")
  b = 1.001_DFP
  CALL OK(.NOT. (a.APPROXEQ.b), "APPROXEQ: different values")
  CALL OK(.NOT. (b.APPROXEQ.a), "APPROXEQ: different values swapped")
  b = -one
  CALL OK(.NOT. (a.APPROXEQ.b), "APPROXEQ: opposite signs")
END BLOCK

! Test 2: .APPROXEQ. accepts a difference within the tolerance
BLOCK
  REAL(DFP) :: a, b
  a = 0.0_DFP
  b = tinyDiff
  CALL OK(a.APPROXEQ.b, "APPROXEQ: difference 1.0E-16")
  CALL OK(b.APPROXEQ.a, "APPROXEQ: difference 1.0E-16 swapped")
END BLOCK

! Test 3: .APPROXEQ. is elemental
BLOCK
  REAL(DFP) :: a(3), b(3)
  LOGICAL(LGT) :: ans(3)
  a = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  b = [1.0_DFP, 2.5_DFP, 3.0_DFP]
  ans = a.APPROXEQ.b
  CALL OK(ans(1) .AND. ans(3) .AND. .NOT. ans(2), &
          "APPROXEQ: elemental on arrays")
END BLOCK

! Test 4: .APPROXEQA. gives the same answer as .APPROXEQ.
BLOCK
  REAL(DFP) :: a, b
  a = one
  b = one
  CALL OK(a.APPROXEQA.b, "APPROXEQA: equal values")
  b = 1.001_DFP
  CALL OK(.NOT. (a.APPROXEQA.b), "APPROXEQA: different values")
  a = 0.0_DFP
  b = tinyDiff
  CALL OK(a.APPROXEQA.b, "APPROXEQA: difference 1.0E-16")
END BLOCK

! Test 5: .APPROXEQR. for equal and clearly different values
BLOCK
  REAL(DFP) :: a, b
  a = big
  b = big
  CALL OK(a.APPROXEQR.b, "APPROXEQR: equal values")
  b = 1.001_DFP * big
  CALL OK(.NOT. (a.APPROXEQR.b), "APPROXEQR: different values")
END BLOCK

! Test 6: .APPROXEQR. scales the tolerance with the larger value
BLOCK
  REAL(DFP) :: a, b
  a = big
  b = NEAREST(a, 1.0_DFP)
  CALL OK(a.APPROXEQR.b, "APPROXEQR: adjacent large values")
  a = 0.0_DFP
  b = tinyDiff
  CALL OK(a.APPROXEQR.b, "APPROXEQR: zero and 1.0E-16")
END BLOCK

END PROGRAM main
