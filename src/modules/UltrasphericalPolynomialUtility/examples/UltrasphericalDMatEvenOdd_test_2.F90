!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing UltrasphericalDMatEvenOdd for even n

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalDMatEvenOdd
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalDMatrix
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: lambda = 0.5_DFP
REAL(DFP), PARAMETER :: marker = -99.0_DFP

! Test 1: n=2 with the nodes -1, 0, 1
BLOCK
  REAL(DFP) :: D(0:2, 0:2), e(0:0, 0:1), o(0:1, 0:0)
  D(0, :) = [-1.5_DFP, 2.0_DFP, -0.5_DFP]
  D(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  D(2, :) = [0.5_DFP, -2.0_DFP, 1.5_DFP]
  e = marker
  o = marker
  CALL UltrasphericalDMatEvenOdd(n=2_I4B, D=D, e=e, o=o)
  CALL OK(ABS(e(0, 0) + 2.0_DFP) .LT. tol, "n=2, e(0, 0)")
  CALL OK(ABS(e(0, 1) - 2.0_DFP) .LT. tol, "n=2, e(0, 1)")
  CALL OK(ABS(o(0, 0) + 1.0_DFP) .LT. tol, "n=2, o(0, 0)")
  CALL OK(ABS(o(1, 0) + 1.0_DFP) .LT. tol, "n=2, o(1, 0)")
END BLOCK

! Test 2: n=4, the blocks differentiate an even and an odd function
BLOCK
  REAL(DFP) :: x(0:4), w(0:4), D(0:4, 0:4), e(0:1, 0:2), o(0:2, 0:1)
  CALL UltrasphericalQuadrature(n=5_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%Gauss)
  D = UltrasphericalDMatrix(n=4_I4B, lambda=lambda, x=x, &
                            quadType=qp%Gauss)
  e = marker
  o = marker
  CALL UltrasphericalDMatEvenOdd(n=4_I4B, D=D, e=e, o=o)
  CALL OK(MAXVAL(ABS(MATMUL(e, x(0:2)**2) - 2.0_DFP * x(0:1))) &
          .LT. tol, "n=4, even block applied to x**2")
  CALL OK(MAXVAL(ABS(MATMUL(o, x(0:1)**3) - 3.0_DFP * x(0:2)**2)) &
          .LT. tol, "n=4, odd block applied to x**3")
END BLOCK
END PROGRAM main
