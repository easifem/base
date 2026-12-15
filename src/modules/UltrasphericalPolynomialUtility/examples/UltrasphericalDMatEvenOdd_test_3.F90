!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing UltrasphericalDMatEvenOdd for even n at Gauss Lobatto
! points

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalDMatEvenOdd
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalDMatrix
USE UltrasphericalPolynomialUtility, ONLY: UltrasphericalQuadrature
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: lambda = 0.5_DFP
REAL(DFP), PARAMETER :: marker = -99.0_DFP

! Test 1: n=6, e(0:2, 0:3) and o(0:3, 0:2)
BLOCK
  REAL(DFP) :: x(0:6), w(0:6), D(0:6, 0:6), e(0:2, 0:3), o(0:3, 0:2)
  REAL(DFP) :: fe(0:3), fo(0:2)
  CALL UltrasphericalQuadrature(n=7_I4B, lambda=lambda, pt=x, wt=w, &
                                quadType=qp%GaussLobatto)
  D = UltrasphericalDMatrix(n=6_I4B, lambda=lambda, x=x, &
                            quadType=qp%GaussLobatto)
  e = marker
  o = marker
  CALL UltrasphericalDMatEvenOdd(n=6_I4B, D=D, e=e, o=o)

  ! even function x**4 + x**2, its derivative at the nodes 0 to 2
  fe = x(0:3)**4 + x(0:3)**2
  CALL OK(MAXVAL(ABS(MATMUL(e, fe) - 4.0_DFP * x(0:2)**3 &
                     - 2.0_DFP * x(0:2))) .LT. tol, &
          "n=6, even block applied to x**4 + x**2")

  ! odd function x**5 + x, its derivative at the nodes 0 to 3
  fo = x(0:2)**5 + x(0:2)
  CALL OK(MAXVAL(ABS(MATMUL(o, fo) - 5.0_DFP * x(0:3)**4 - 1.0_DFP)) &
          .LT. tol, "n=6, odd block applied to x**5 + x")
END BLOCK

! Test 2: n=2, the first row of e and the last row of o
BLOCK
  REAL(DFP) :: D(0:2, 0:2), e(0:0, 0:1), o(0:1, 0:0)
  D(0, :) = [-1.5_DFP, 2.0_DFP, -0.5_DFP]
  D(1, :) = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  D(2, :) = [0.5_DFP, -2.0_DFP, 1.5_DFP]
  e = marker
  o = marker
  CALL UltrasphericalDMatEvenOdd(n=2_I4B, D=D, e=e, o=o)
  CALL OK(ABS(e(0, 1) - 2.0_DFP) .LT. tol, "n=2, e(0, 1) = D(0, 1)")
  CALL OK(ABS(o(1, 0) + 1.0_DFP) .LT. tol, &
          "n=2, o(1, 0) = D(1, 0) - D(1, 2)")
END BLOCK

END PROGRAM main
