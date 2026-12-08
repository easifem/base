!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Pi of GlobalData is accurate to the precision of DFP

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Pi agrees with ACOS(-1) to a few units of EPSILON
BLOCK
  REAL(DFP) :: tol
  tol = 4.0_DFP * EPSILON(1.0_DFP)
  CALL OK(ABS(Pi - ACOS(-1.0_DFP)) .LT. tol, "Pi to working precision")
END BLOCK

! Test 2: the cosine of Pi/2 is zero to working precision
BLOCK
  REAL(DFP) :: tol
  tol = 4.0_DFP * EPSILON(1.0_DFP)
  CALL OK(ABS(COS(0.5_DFP * Pi)) .LT. tol, "COS(Pi/2)")
END BLOCK

END PROGRAM main
