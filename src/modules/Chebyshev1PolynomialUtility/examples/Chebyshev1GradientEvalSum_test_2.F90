!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1GradientEvalSum at one point and for higher derivatives

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalSum
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientEvalSum
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP
INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP) :: coeff(0:n), xv(3), d1, d2, d3

coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP]
xv = [-0.5_DFP, 0.0_DFP, x]

d1 = 2.0_DFP + 3.0_DFP * (4.0_DFP * x) &
     + 4.0_DFP * (12.0_DFP * x**2 - 3.0_DFP) &
     + 5.0_DFP * (32.0_DFP * x**3 - 16.0_DFP * x)
d2 = 3.0_DFP * 4.0_DFP + 4.0_DFP * (24.0_DFP * x) &
     + 5.0_DFP * (96.0_DFP * x**2 - 16.0_DFP)
d3 = 4.0_DFP * 24.0_DFP + 5.0_DFP * (192.0_DFP * x)

! Test 1: first derivative at one point
BLOCK
  REAL(DFP) :: ans
  ans = Chebyshev1GradientEvalSum(n=n, x=x, coeff=coeff)
  CALL OK(ABS(ans - d1) .LT. tol, "first derivative, scalar x")
END BLOCK

! Test 2: kth derivative at one point
BLOCK
  REAL(DFP) :: ans
  ans = Chebyshev1GradientEvalSum(n=n, x=x, coeff=coeff, k=1_I4B)
  CALL OK(ABS(ans - d1) .LT. tol, "k=1, scalar x")
  ans = Chebyshev1GradientEvalSum(n=n, x=x, coeff=coeff, k=2_I4B)
  CALL OK(ABS(ans - d2) .LT. tol, "k=2, scalar x")
  ans = Chebyshev1GradientEvalSum(n=n, x=x, coeff=coeff, k=3_I4B)
  CALL OK(ABS(ans - d3) .LT. tol, "k=3, scalar x")
END BLOCK

! Test 3: kth derivative at several points
BLOCK
  REAL(DFP) :: ans(3)
  ans = Chebyshev1GradientEvalSum(n=n, x=xv, coeff=coeff, k=2_I4B)
  CALL OK(ABS(ans(3) - d2) .LT. tol, "k=2, vector x")
  ans = Chebyshev1GradientEvalSum(n=n, x=xv, coeff=coeff, k=3_I4B)
  CALL OK(ABS(ans(3) - d3) .LT. tol, "k=3, vector x")
END BLOCK

! Test 4: k=0 is the sum itself
BLOCK
  REAL(DFP) :: ans, ansv(3), expected(3)
  expected = Chebyshev1EvalSum(n=n, x=xv, coeff=coeff)
  ans = Chebyshev1GradientEvalSum(n=n, x=x, coeff=coeff, k=0_I4B)
  ansv = Chebyshev1GradientEvalSum(n=n, x=xv, coeff=coeff, k=0_I4B)
  CALL OK(ABS(ans - expected(3)) .LT. tol, "k=0, scalar x")
  CALL OK(MAXVAL(ABS(ansv - expected)) .LT. tol, "k=0, vector x")
END BLOCK

! Test 5: derivatives above the degree vanish
BLOCK
  REAL(DFP) :: ans, ansv(3)
  ans = Chebyshev1GradientEvalSum(n=n, x=x, coeff=coeff, k=n + 1_I4B)
  ansv = Chebyshev1GradientEvalSum(n=n, x=xv, coeff=coeff, k=n + 1_I4B)
  CALL OK(ABS(ans) .LT. tol, "k=n+1 is zero, scalar x")
  CALL OK(MAXVAL(ABS(ansv)) .LT. tol, "k=n+1 is zero, vector x")
END BLOCK
END PROGRAM main
