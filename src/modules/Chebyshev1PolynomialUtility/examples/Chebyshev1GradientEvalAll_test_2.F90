!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1GradientEvalAll at one point

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientEvalAll
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: analytic derivatives at an interior point
BLOCK
  REAL(DFP), PARAMETER :: x = 0.3_DFP
  REAL(DFP) :: ans(5), expected(5)
  ans = Chebyshev1GradientEvalAll(n=4_I4B, x=x)
  expected = [0.0_DFP, 1.0_DFP, 4.0_DFP * x, &
              12.0_DFP * x**2 - 3.0_DFP, 32.0_DFP * x**3 - 16.0_DFP * x]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "degrees 0 to 4")
END BLOCK

! Test 2: the derivative of degree n at x=1 is n**2
BLOCK
  INTEGER(I4B) :: ii
  REAL(DFP) :: ans(7), expected(7)
  ans = Chebyshev1GradientEvalAll(n=6_I4B, x=1.0_DFP)
  expected = [(REAL(ii * ii, DFP), ii=0, 6)]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "endpoint value n**2")
END BLOCK

! Test 3: smallest degree
BLOCK
  REAL(DFP) :: ans(1)
  ans = Chebyshev1GradientEvalAll(n=0_I4B, x=0.3_DFP)
  CALL OK(ABS(ans(1)) .LT. tol, "n=0 gives zero")
END BLOCK
END PROGRAM main
