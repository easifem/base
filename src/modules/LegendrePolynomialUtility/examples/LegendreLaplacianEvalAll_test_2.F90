!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LegendreLaplacianEvalAll against analytic second derivatives

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreLaplacianEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: one point, degrees 0 to 3
BLOCK
  REAL(DFP), PARAMETER :: x = 0.3_DFP
  REAL(DFP) :: ans(4), expected(4)
  ans = LegendreLaplacianEvalAll(n=3_I4B, x=x)
  expected = [0.0_DFP, 0.0_DFP, 3.0_DFP, 15.0_DFP * x]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "scalar x")
END BLOCK

! Test 2: many points, one row per point
BLOCK
  REAL(DFP) :: x(3), ans(3, 4)
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = LegendreLaplacianEvalAll(n=3_I4B, x=x)
  CALL OK(MAXVAL(ABS(ans(:, 1:2))) .LT. tol, "degrees 0 and 1 vanish")
  CALL OK(MAXVAL(ABS(ans(:, 3) - 3.0_DFP)) .LT. tol, "P2'' = 3")
  CALL OK(MAXVAL(ABS(ans(:, 4) - 15.0_DFP * x)) .LT. tol, "P3'' = 15x")
END BLOCK
END PROGRAM main
