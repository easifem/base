!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreGradientEvalSum at one point and for order k

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreEvalSum
USE LegendrePolynomialUtility, ONLY: LegendreGradientEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP) :: coeff(0:n)

coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]

! Test 1: first derivative at one point
BLOCK
  REAL(DFP) :: x, ans, expected

  x = 0.3_DFP
  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff)
  expected = 2.0_DFP + 9.0_DFP * x + 2.0_DFP * (15.0_DFP * x**2 - 3.0_DFP)
  CALL OK(ABS(ans - expected) .LT. tol, "first derivative at one point")

  ans = LegendreGradientEvalSum(n=0_I4B, x=x, coeff=coeff(0:0))
  CALL OK(ABS(ans) .LT. tol, "derivative of a constant is zero")
END BLOCK

! Test 2: kth derivative at one point
BLOCK
  REAL(DFP) :: x, ans, expected

  x = 0.3_DFP

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=0_I4B)
  expected = LegendreEvalSum(n=n, x=x, coeff=coeff)
  CALL OK(ABS(ans - expected) .LT. tol, "k=0 returns the sum")

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=1_I4B)
  expected = LegendreGradientEvalSum(n=n, x=x, coeff=coeff)
  CALL OK(ABS(ans - expected) .LT. tol, "k=1 returns first derivative")

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=2_I4B)
  expected = 9.0_DFP + 60.0_DFP * x
  CALL OK(ABS(ans - expected) .LT. tol, "k=2 returns second derivative")

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=3_I4B)
  CALL OK(ABS(ans - 60.0_DFP) .LT. tol, "k=3 returns third derivative")

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=4_I4B)
  CALL OK(ABS(ans) .LT. tol, "k greater than n returns zero")
END BLOCK

! Test 3: kth derivative at many points
BLOCK
  REAL(DFP) :: x(3), ans(3), expected(3)

  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=1_I4B)
  expected = LegendreGradientEvalSum(n=n, x=x, coeff=coeff)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "k=1 at many points")

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=2_I4B)
  expected = 9.0_DFP + 60.0_DFP * x
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "k=2 at many points")

  ans = LegendreGradientEvalSum(n=n, x=x, coeff=coeff, k=4_I4B)
  CALL OK(ALL(ABS(ans) .LT. tol), "k greater than n at many points")
END BLOCK

END PROGRAM main
