!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1LaplacianEvalAll against analytic second derivatives

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1LaplacianEvalAll
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: scalar x
BLOCK
  REAL(DFP), PARAMETER :: x = 0.3_DFP
  REAL(DFP) :: ans(5), expected(5)
  ans = Chebyshev1LaplacianEvalAll(n=4_I4B, x=x)
  expected = [0.0_DFP, 0.0_DFP, 4.0_DFP, 24.0_DFP * x, &
              96.0_DFP * x**2 - 16.0_DFP]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "scalar x")
END BLOCK

! Test 2: vector x, points in rows
BLOCK
  REAL(DFP) :: x(3), ans(3, 5)
  x = [-0.5_DFP, 0.1_DFP, 0.3_DFP]
  ans = Chebyshev1LaplacianEvalAll(n=4_I4B, x=x)
  CALL OK(MAXVAL(ABS(ans(:, 1:2))) .LT. tol, "degrees 0 and 1 vanish")
  CALL OK(MAXVAL(ABS(ans(:, 4) - 24.0_DFP * x)) .LT. tol, "degree 3")
  CALL OK(MAXVAL(ABS(ans(:, 5) - (96.0_DFP * x**2 - 16.0_DFP))) &
          .LT. tol, "degree 4")
END BLOCK
END PROGRAM main
