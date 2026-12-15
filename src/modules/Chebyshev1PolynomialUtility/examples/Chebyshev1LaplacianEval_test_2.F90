!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1LaplacianEval against analytic second derivatives

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1LaplacianEval
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: x(3), ansv(3), ans

x = [-0.5_DFP, 0.1_DFP, 0.3_DFP]

! Test 1: scalar x
ans = Chebyshev1LaplacianEval(n=2_I4B, x=x(3))
CALL OK(ABS(ans - 4.0_DFP) .LT. tol, "n=2, scalar x")
ans = Chebyshev1LaplacianEval(n=3_I4B, x=x(3))
CALL OK(ABS(ans - 24.0_DFP * x(3)) .LT. tol, "n=3, scalar x")
ans = Chebyshev1LaplacianEval(n=1_I4B, x=x(3))
CALL OK(ABS(ans) .LT. tol, "n=1, scalar x")

! Test 2: vector x
ansv = Chebyshev1LaplacianEval(n=4_I4B, x=x)
CALL OK(MAXVAL(ABS(ansv - (96.0_DFP * x**2 - 16.0_DFP))) .LT. tol, &
        "n=4, vector x")
END PROGRAM main
