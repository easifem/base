!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalLaplacianEval against the exact values

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalLaplacianEval
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.1_DFP, 0.7_DFP]

! Test 1: single point, second derivative of 8x**3 - 4x
BLOCK
  REAL(DFP) :: ans
  ans = UltrasphericalLaplacianEval(n=3_I4B, lambda=lambda, x=x(3))
  CALL OK(ABS(ans - 48.0_DFP * x(3)) .LT. tol, "scalar x, n=3")
END BLOCK

! Test 2: many points
BLOCK
  REAL(DFP) :: ans(3)
  ans = UltrasphericalLaplacianEval(n=3_I4B, lambda=lambda, x=x)
  CALL OK(MAXVAL(ABS(ans - 48.0_DFP * x)) .LT. tol, "vector x, n=3")
END BLOCK

! Test 3: degree one has zero second derivative
BLOCK
  REAL(DFP) :: ans(3)
  ans = UltrasphericalLaplacianEval(n=1_I4B, lambda=lambda, x=x)
  CALL OK(MAXVAL(ABS(ans)) .LT. tol, "vector x, n=1")
END BLOCK
END PROGRAM main
