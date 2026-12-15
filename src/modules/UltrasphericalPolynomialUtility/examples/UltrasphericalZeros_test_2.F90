!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalZeros for lambda=1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalZeros
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: mypi = 3.14159265358979324_DFP

! Test 1: zeros of U_5 are COS(k*pi/6), in increasing order
BLOCK
  REAL(DFP) :: ans(5), expected(5)
  INTEGER(I4B) :: ii
  DO ii = 1, 5
    expected(ii) = COS(REAL(6 - ii, DFP) * mypi / 6.0_DFP)
  END DO
  ans = UltrasphericalZeros(n=5_I4B, lambda=lambda)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "zeros for n=5")
END BLOCK

! Test 2: the only zero for n=1 is zero
BLOCK
  REAL(DFP) :: ans(1)
  ans = UltrasphericalZeros(n=1_I4B, lambda=lambda)
  CALL OK(ABS(ans(1)) .LT. tol, "zero for n=1")
END BLOCK
END PROGRAM main
