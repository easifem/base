!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: LegendreLaplacianEval against analytic second derivatives

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreLaplacianEval
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 0.7_DFP]

! Test 1: one point
BLOCK
  REAL(DFP) :: ans
  ans = LegendreLaplacianEval(n=1_I4B, x=0.3_DFP)
  CALL OK(ABS(ans) .LT. tol, "n=1, scalar x")
  ans = LegendreLaplacianEval(n=2_I4B, x=0.3_DFP)
  CALL OK(ABS(ans - 3.0_DFP) .LT. tol, "n=2, scalar x")
  ans = LegendreLaplacianEval(n=3_I4B, x=0.3_DFP)
  CALL OK(ABS(ans - 4.5_DFP) .LT. tol, "n=3, scalar x")
END BLOCK

! Test 2: many points; P4'' = (105 x**2 - 15) / 2
BLOCK
  REAL(DFP) :: ans(3)
  ans = LegendreLaplacianEval(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(ans - (52.5_DFP * x**2 - 7.5_DFP))) .LT. tol, &
          "n=4, vector x")
END BLOCK
END PROGRAM main
