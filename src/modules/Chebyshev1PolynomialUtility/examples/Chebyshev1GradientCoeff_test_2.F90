!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1GradientCoeff for small and larger degrees

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalSum
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientCoeff
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientEvalSum
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: the derivative of a constant is zero
BLOCK
  REAL(DFP) :: c(0:0), d(0:0)
  c = 3.0_DFP
  d = Chebyshev1GradientCoeff(n=0_I4B, coeff=c)
  CALL OK(ABS(d(0)) .LT. tol, "n=0")
END BLOCK

! Test 2: the derivative of T0 + 3 T1 is 3 T0
BLOCK
  REAL(DFP) :: c(0:1), d(0:1)
  c = [1.0_DFP, 3.0_DFP]
  d = Chebyshev1GradientCoeff(n=1_I4B, coeff=c)
  CALL OK(MAXVAL(ABS(d - [3.0_DFP, 0.0_DFP])) .LT. tol, "n=1")
END BLOCK

! Test 3: both forms of the derivative agree for n=5
BLOCK
  INTEGER(I4B), PARAMETER :: n = 5
  REAL(DFP) :: c(0:n), d(0:n), x(3), y1(3), y2(3)
  c = [1.0_DFP, -2.0_DFP, 3.0_DFP, 0.5_DFP, -1.0_DFP, 2.0_DFP]
  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  d = Chebyshev1GradientCoeff(n=n, coeff=c)
  y1 = Chebyshev1EvalSum(n=n, x=x, coeff=d)
  y2 = Chebyshev1GradientEvalSum(n=n, x=x, coeff=c)
  CALL OK(MAXVAL(ABS(y1 - y2)) .LT. tol, "n=5")
END BLOCK
END PROGRAM main
