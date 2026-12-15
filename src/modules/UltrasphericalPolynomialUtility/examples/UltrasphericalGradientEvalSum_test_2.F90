!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalGradientEvalSum, first and kth derivative

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEvalSum
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalGradientEvalSum
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP) :: x(3), d1(3), d2(3), coeff(0:3)

x = [-0.5_DFP, 0.1_DFP, 0.7_DFP]
coeff = [1.0_DFP, -2.0_DFP, 0.5_DFP, 3.0_DFP]
d1 = coeff(1) * 2.0_DFP + coeff(2) * 8.0_DFP * x &
     + coeff(3) * (24.0_DFP * x**2 - 4.0_DFP)
d2 = coeff(2) * 8.0_DFP + coeff(3) * 48.0_DFP * x

! Test 1: first derivative without k
BLOCK
  REAL(DFP) :: ans, vec(3)
  ans = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x(2), &
                                      coeff=coeff)
  vec = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x, &
                                      coeff=coeff)
  CALL OK(ABS(ans - d1(2)) .LT. tol, "scalar x, first derivative")
  CALL OK(MAXVAL(ABS(vec - d1)) .LT. tol, "vector x, first derivative")
END BLOCK

! Test 2: k=1 is the first derivative
BLOCK
  REAL(DFP) :: ans, vec(3)
  ans = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x(2), &
                                      coeff=coeff, k=1_I4B)
  vec = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x, &
                                      coeff=coeff, k=1_I4B)
  CALL OK(ABS(ans - d1(2)) .LT. tol, "scalar x, k=1")
  CALL OK(MAXVAL(ABS(vec - d1)) .LT. tol, "vector x, k=1")
END BLOCK

! Test 3: k=2 is the second derivative
BLOCK
  REAL(DFP) :: ans, vec(3)
  ans = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x(2), &
                                      coeff=coeff, k=2_I4B)
  vec = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x, &
                                      coeff=coeff, k=2_I4B)
  CALL OK(ABS(ans - d2(2)) .LT. tol, "scalar x, k=2")
  CALL OK(MAXVAL(ABS(vec - d2)) .LT. tol, "vector x, k=2")
END BLOCK

! Test 4: k=0 is the expansion itself
BLOCK
  REAL(DFP) :: ans(3), expected(3)
  expected = UltrasphericalEvalSum(n=3_I4B, lambda=lambda, x=x, &
                                   coeff=coeff)
  ans = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x, &
                                      coeff=coeff, k=0_I4B)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "vector x, k=0")
END BLOCK

! Test 5: k greater than n gives zero
BLOCK
  REAL(DFP) :: ans
  ans = UltrasphericalGradientEvalSum(n=3_I4B, lambda=lambda, x=x(2), &
                                      coeff=coeff, k=4_I4B)
  CALL OK(ABS(ans) .LT. tol, "scalar x, k greater than n")
END BLOCK
END PROGRAM main
