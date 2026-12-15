!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1EvalSum at one point

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalSum
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP

! Test 1: sum of four modes against the analytic polynomials
BLOCK
  REAL(DFP) :: coeff(0:3), ans, expected
  coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  ans = Chebyshev1EvalSum(n=3_I4B, x=x, coeff=coeff)
  expected = 1.0_DFP + 2.0_DFP * x + 3.0_DFP * (2.0_DFP * x**2 - 1.0_DFP) &
             + 4.0_DFP * (4.0_DFP * x**3 - 3.0_DFP * x)
  CALL OK(ABS(ans - expected) .LT. tol, "sum of four modes")
END BLOCK

! Test 2: the constant mode keeps its full coefficient
BLOCK
  REAL(DFP) :: coeff(0:0)
  coeff = 5.0_DFP
  CALL OK(ABS(Chebyshev1EvalSum(n=0_I4B, x=x, coeff=coeff) - 5.0_DFP) &
          .LT. tol, "n=0 gives the constant coefficient")
END BLOCK
END PROGRAM main
