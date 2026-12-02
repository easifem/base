!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalGradientEvalAll at a single point

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalGradientEvalAll
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP

! Test 1: derivatives of degrees 0 to 3 for lambda=1
BLOCK
  REAL(DFP) :: ans(4), expected(4)
  expected = [0.0_DFP, 2.0_DFP, 8.0_DFP * x, 24.0_DFP * x**2 - 4.0_DFP]
  ans = UltrasphericalGradientEvalAll(n=3_I4B, lambda=lambda, x=x)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "scalar x, n=3")
END BLOCK

! Test 2: n=0 returns a single zero
BLOCK
  REAL(DFP) :: ans(1)
  ans = UltrasphericalGradientEvalAll(n=0_I4B, lambda=lambda, x=x)
  CALL OK(ABS(ans(1)) .LT. tol, "scalar x, n=0")
END BLOCK
END PROGRAM main
