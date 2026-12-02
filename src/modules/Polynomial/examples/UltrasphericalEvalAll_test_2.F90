!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalEvalAll at a single point

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalEvalAll
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP

! Test 1: degrees 0 to 3 for lambda=1
BLOCK
  REAL(DFP) :: ans(4), expected(4)
  expected = [1.0_DFP, 2.0_DFP * x, 4.0_DFP * x**2 - 1.0_DFP, &
              8.0_DFP * x**3 - 4.0_DFP * x]
  ans = UltrasphericalEvalAll(n=3_I4B, lambda=lambda, x=x)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "scalar x, n=3")
END BLOCK

! Test 2: n=0 returns a single one
BLOCK
  REAL(DFP) :: ans(1)
  ans = UltrasphericalEvalAll(n=0_I4B, lambda=lambda, x=x)
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "scalar x, n=0")
END BLOCK
END PROGRAM main
