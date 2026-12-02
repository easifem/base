!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalNormSQR for low and high degrees

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalNormSQR
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: mypi = 3.14159265358979324_DFP

! Test 1: lambda=1, the norm is pi/2 for every degree
CALL CheckChebyshev(0_I4B, "lambda=1, n=0")
CALL CheckChebyshev(3_I4B, "lambda=1, n=3")
CALL CheckChebyshev(12_I4B, "lambda=1, n=12")
CALL CheckChebyshev(13_I4B, "lambda=1, n=13")
CALL CheckChebyshev(20_I4B, "lambda=1, n=20")

! Test 2: lambda=0.5, the norm is 2/(2n+1)
CALL CheckLegendre(0_I4B, "lambda=0.5, n=0")
CALL CheckLegendre(12_I4B, "lambda=0.5, n=12")
CALL CheckLegendre(15_I4B, "lambda=0.5, n=15")

CONTAINS

SUBROUTINE CheckChebyshev(n, msg)
  INTEGER(I4B), INTENT(IN) :: n
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP) :: ans
  ans = UltrasphericalNormSQR(n=n, lambda=1.0_DFP)
  CALL OK(ABS(ans - 0.5_DFP * mypi) .LT. tol, msg)
END SUBROUTINE CheckChebyshev

SUBROUTINE CheckLegendre(n, msg)
  INTEGER(I4B), INTENT(IN) :: n
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP) :: ans
  ans = UltrasphericalNormSQR(n=n, lambda=0.5_DFP)
  CALL OK(ABS(ans - 2.0_DFP / (2.0_DFP * n + 1.0_DFP)) .LT. tol, msg)
END SUBROUTINE CheckLegendre

END PROGRAM main
