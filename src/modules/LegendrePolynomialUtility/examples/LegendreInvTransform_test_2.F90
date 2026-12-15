!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreInvTransform at one point and as inverse transform

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreInvTransform
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE LegendrePolynomialUtility, ONLY: LegendreTransform
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: value at one point
BLOCK
  REAL(DFP) :: x, ans, expected, coeff(0:2)

  x = 0.3_DFP
  coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ans = LegendreInvTransform(n=2_I4B, coeff=coeff, x=x)
  expected = 1.0_DFP + 2.0_DFP * x + 1.5_DFP * (3.0_DFP * x**2 - 1.0_DFP)
  CALL OK(ABS(ans - expected) .LT. tol, "value at one point")
END BLOCK

! Test 2: the inverse transform recovers the values at the points
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: pt(0:n), wt(0:n), fval(0:n), coeff(0:n), ans(0:n)

  fval = [1.0_DFP, -2.0_DFP, 0.5_DFP, 4.0_DFP, 3.0_DFP]

  CALL LegendreQuadrature(n=n + 1_I4B, pt=pt, wt=wt, quadType=qp%Gauss)
  coeff = LegendreTransform(n=n, coeff=fval, x=pt, w=wt, quadType=qp%Gauss)
  ans = LegendreInvTransform(n=n, coeff=coeff, x=pt)
  CALL OK(ALL(ABS(ans - fval) .LT. tol), "round trip with Gauss points")

  CALL LegendreQuadrature(n=n + 1_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussLobatto)
  coeff = LegendreTransform(n=n, coeff=fval, x=pt, w=wt, &
                            quadType=qp%GaussLobatto)
  ans = LegendreInvTransform(n=n, coeff=coeff, x=pt)
  CALL OK(ALL(ABS(ans - fval) .LT. tol), "round trip with Lobatto points")
END BLOCK

END PROGRAM main
