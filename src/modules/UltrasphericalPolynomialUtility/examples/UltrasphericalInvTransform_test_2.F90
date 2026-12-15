!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalInvTransform at a point and at many points

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalInvTransform
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP) :: x(3), expected(3), coeff(0:2)

x = [-0.5_DFP, 0.1_DFP, 0.7_DFP]
coeff = [1.0_DFP, -2.0_DFP, 0.5_DFP]
expected = coeff(0) + coeff(1) * 2.0_DFP * x &
           + coeff(2) * (4.0_DFP * x**2 - 1.0_DFP)

! Test 1: single point
BLOCK
  REAL(DFP) :: ans
  ans = UltrasphericalInvTransform(n=2_I4B, lambda=lambda, &
                                   coeff=coeff, x=x(3))
  CALL OK(ABS(ans - expected(3)) .LT. tol, "scalar x")
END BLOCK

! Test 2: many points
BLOCK
  REAL(DFP) :: ans(3)
  ans = UltrasphericalInvTransform(n=2_I4B, lambda=lambda, &
                                   coeff=coeff, x=x)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "vector x")
END BLOCK
END PROGRAM main
