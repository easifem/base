!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1GradientCoeff gives the full derivative for n=1

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalSum
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientCoeff
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientEvalSum
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: the derivative of T1 = x is 1 = T0
BLOCK
  REAL(DFP) :: c(0:1), d(0:1)
  c = [0.0_DFP, 1.0_DFP]
  d = Chebyshev1GradientCoeff(n=1_I4B, coeff=c)
  CALL OK(MAXVAL(ABS(d - [1.0_DFP, 0.0_DFP])) .LT. tol, "n=1, T1")
END BLOCK

! Test 2: n=1, both forms of the derivative agree
BLOCK
  REAL(DFP) :: c(0:1), d(0:1), x(3), y1(3), y2(3)
  c = [2.0_DFP, -5.0_DFP]
  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  d = Chebyshev1GradientCoeff(n=1_I4B, coeff=c)
  y1 = Chebyshev1EvalSum(n=1_I4B, x=x, coeff=d)
  y2 = Chebyshev1GradientEvalSum(n=1_I4B, x=x, coeff=c)
  CALL OK(MAXVAL(ABS(y1 - y2)) .LT. tol, "n=1, EvalSum")
END BLOCK

! Test 3: the derivative of T2 is 4 T1
BLOCK
  REAL(DFP) :: c(0:2), d(0:2)
  c = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  d = Chebyshev1GradientCoeff(n=2_I4B, coeff=c)
  CALL OK(MAXVAL(ABS(d - [0.0_DFP, 4.0_DFP, 0.0_DFP])) .LT. tol, &
          "n=2, T2")
END BLOCK
END PROGRAM main
