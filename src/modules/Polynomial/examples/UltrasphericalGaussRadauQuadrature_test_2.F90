!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalGaussRadauQuadrature at the right end

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: &
  UltrasphericalGaussRadauQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 1.0_DFP
REAL(DFP), PARAMETER :: mypi = 3.14159265358979324_DFP

! Test 1: two points, the free node is -0.25
BLOCK
  REAL(DFP) :: x(2), w(2)
  CALL UltrasphericalGaussRadauQuadrature(a=1.0_DFP, n=1_I4B, &
                                          lambda=lambda, pt=x, wt=w)
  CALL OK(MAXVAL(ABS(x - [-0.25_DFP, 1.0_DFP])) .LT. tol, &
          "nodes of the two point rule")
  CALL OK(ABS(SUM(w) - 0.5_DFP * mypi) .LT. tol, "sum of weights")
  CALL OK(ABS(SUM(w * x)) .LT. tol, "first moment")
  CALL OK(ABS(SUM(w * x**2) - 0.125_DFP * mypi) .LT. tol, &
          "second moment")
END BLOCK

! Test 2: the nodes do not depend on wt
BLOCK
  REAL(DFP) :: x(4), x0(4), w(4)
  CALL UltrasphericalGaussRadauQuadrature(a=1.0_DFP, n=3_I4B, &
                                          lambda=lambda, pt=x, wt=w)
  CALL UltrasphericalGaussRadauQuadrature(a=1.0_DFP, n=3_I4B, &
                                          lambda=lambda, pt=x0)
  CALL OK(MAXVAL(ABS(x - x0)) .LT. tol, "nodes without wt")
END BLOCK
END PROGRAM main
