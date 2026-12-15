!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreTransform of a function and on Lobatto points

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE LegendrePolynomialUtility, ONLY: LegendreTransform
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
PROCEDURE(iface_1DFunction), POINTER :: f

f => SquareFunc

! Test 1: f(x) = x*x on [0, 2].
! Here x = 1 + xi, hence f = 4/3 P0 + 2 P1 + 2/3 P2 in xi.
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2
  REAL(DFP) :: ans(0:n), expected(0:n)

  expected = [4.0_DFP / 3.0_DFP, 2.0_DFP, 2.0_DFP / 3.0_DFP]

  ans = LegendreTransform(n=n, f=f, quadType=qp%Gauss, x1=0.0_DFP, &
                          x2=2.0_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "function with Gauss")

  ans = LegendreTransform(n=n, f=f, quadType=qp%GaussRadauLeft, &
                          x1=0.0_DFP, x2=2.0_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "function with GaussRadauLeft")

  ans = LegendreTransform(n=n, f=f, quadType=qp%GaussRadauRight, &
                          x1=0.0_DFP, x2=2.0_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "function with GaussRadauRight")

  ans = LegendreTransform(n=n, f=f, quadType=qp%GaussLobatto, &
                          x1=0.0_DFP, x2=2.0_DFP)
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "function with GaussLobatto")
END BLOCK

! Test 2: values at n+1 Lobatto points.
! The rule is not exact for Pn*Pn, the routine corrects the last coefficient.
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3
  REAL(DFP) :: pt(0:n), wt(0:n), fval(0:n), ans(0:n), expected(0:n)

  CALL LegendreQuadrature(n=n + 1_I4B, pt=pt, wt=wt, &
                          quadType=qp%GaussLobatto)
  fval = 1.0_DFP + 2.0_DFP * (5.0_DFP * pt**3 - 3.0_DFP * pt)
  ans = LegendreTransform(n=n, coeff=fval, x=pt, w=wt, &
                          quadType=qp%GaussLobatto)

  expected = [1.0_DFP, 0.0_DFP, 0.0_DFP, 4.0_DFP]
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "values at n+1 Lobatto points")
END BLOCK

! Test 3: values at more than n+1 Lobatto points, no correction is needed
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3, nips = 5
  REAL(DFP) :: pt(nips), wt(nips), fval(nips), ans(0:n), expected(0:n)

  CALL LegendreQuadrature(n=nips, pt=pt, wt=wt, quadType=qp%GaussLobatto)
  fval = 1.0_DFP + 2.0_DFP * (5.0_DFP * pt**3 - 3.0_DFP * pt)
  ans = LegendreTransform(n=n, coeff=fval, x=pt, w=wt, &
                          quadType=qp%GaussLobatto)

  expected = [1.0_DFP, 0.0_DFP, 0.0_DFP, 4.0_DFP]
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "values at n+2 Lobatto points")
END BLOCK

CONTAINS

PURE FUNCTION SquareFunc(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION SquareFunc

END PROGRAM main
