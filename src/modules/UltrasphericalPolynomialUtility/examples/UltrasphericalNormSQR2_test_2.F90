!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalNormSQR2 for lambda=1 and n=0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalNormSQR2
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: mypi = 3.14159265358979324_DFP

! Test 1: the norm is pi/2 for every degree
BLOCK
  REAL(DFP) :: ans(0:20)
  ans = UltrasphericalNormSQR2(n=20_I4B, lambda=lambda)
  CALL OK(MAXVAL(ABS(ans - 0.5_DFP * mypi)) .LT. tol, "n=20")
END BLOCK

! Test 2: n=0 and n=1
BLOCK
  REAL(DFP) :: ans0(0:0), ans1(0:1)
  ans0 = UltrasphericalNormSQR2(n=0_I4B, lambda=lambda)
  ans1 = UltrasphericalNormSQR2(n=1_I4B, lambda=lambda)
  CALL OK(ABS(ans0(0) - 0.5_DFP * mypi) .LT. tol, "n=0")
  CALL OK(MAXVAL(ABS(ans1 - 0.5_DFP * mypi)) .LT. tol, "n=1")
END BLOCK
END PROGRAM main
