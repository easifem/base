!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalLeadingCoeff for low and high degrees

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalLeadingCoeff
USE UltrasphericalPolynomialUtility, ONLY: &
  UltrasphericalLeadingCoeffRatio
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: lambda=1, the leading coefficient is 2**n
CALL CheckChebyshev(0_I4B, "lambda=1, n=0")
CALL CheckChebyshev(1_I4B, "lambda=1, n=1")
CALL CheckChebyshev(12_I4B, "lambda=1, n=12")
CALL CheckChebyshev(13_I4B, "lambda=1, n=13")
CALL CheckChebyshev(20_I4B, "lambda=1, n=20")

! Test 2: the ratio of two leading coefficients
BLOCK
  REAL(DFP) :: a, b, r
  a = UltrasphericalLeadingCoeff(n=4_I4B, lambda=1.5_DFP)
  b = UltrasphericalLeadingCoeff(n=5_I4B, lambda=1.5_DFP)
  r = UltrasphericalLeadingCoeffRatio(n=4_I4B, lambda=1.5_DFP)
  CALL OK(ABS(b / a - r) .LT. tol, "ratio for n=4, lambda=1.5")
END BLOCK

CONTAINS

SUBROUTINE CheckChebyshev(n, msg)
  INTEGER(I4B), INTENT(IN) :: n
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP) :: ans
  ans = UltrasphericalLeadingCoeff(n=n, lambda=1.0_DFP)
  CALL OK(ABS(ans / 2.0_DFP**n - 1.0_DFP) .LT. tol, msg)
END SUBROUTINE CheckChebyshev

END PROGRAM main
