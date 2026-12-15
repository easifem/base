!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalEvalSum at a point and at many points

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEvalSum
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP) :: x(3), expected(3), coeff(0:3)

x = [-0.5_DFP, 0.1_DFP, 0.7_DFP]
coeff = [1.0_DFP, -2.0_DFP, 0.5_DFP, 3.0_DFP]
expected = coeff(0) + coeff(1) * 2.0_DFP * x &
           + coeff(2) * (4.0_DFP * x**2 - 1.0_DFP) &
           + coeff(3) * (8.0_DFP * x**3 - 4.0_DFP * x)

! Test 1: single point
BLOCK
  REAL(DFP) :: ans
  ans = UltrasphericalEvalSum(n=3_I4B, lambda=lambda, x=x(2), &
                              coeff=coeff)
  CALL OK(ABS(ans - expected(2)) .LT. tol, "scalar x")
END BLOCK

! Test 2: many points
BLOCK
  REAL(DFP) :: ans(3)
  ans = UltrasphericalEvalSum(n=3_I4B, lambda=lambda, x=x, coeff=coeff)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "vector x")
END BLOCK

! Test 3: n=0 gives the first coefficient
BLOCK
  REAL(DFP) :: ans
  ans = UltrasphericalEvalSum(n=0_I4B, lambda=lambda, x=x(1), &
                              coeff=coeff(0:0))
  CALL OK(ABS(ans - coeff(0)) .LT. tol, "n=0")
END BLOCK
END PROGRAM main
