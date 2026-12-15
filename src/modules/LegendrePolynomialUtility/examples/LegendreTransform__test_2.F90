!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreTransform_ with basis values and with a function

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreEvalAll
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE LegendrePolynomialUtility, ONLY: LegendreTransform_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: unused = -99.0_DFP
PROCEDURE(iface_1DFunction), POINTER :: f

f => SquareFunc

! Test 1: basis values PP are given, there are more than n+1 points
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2, nips = 4
  REAL(DFP) :: pt(nips), wt(nips), fval(nips), PP(nips, n + 1)
  REAL(DFP) :: ans(5)
  INTEGER(I4B) :: tsize

  CALL LegendreQuadrature(n=nips, pt=pt, wt=wt, quadType=qp%Gauss)
  PP = LegendreEvalAll(n=n, x=pt)
  fval = 1.0_DFP + 2.0_DFP * pt + 1.5_DFP * (3.0_DFP * pt**2 - 1.0_DFP)

  ans = unused
  CALL LegendreTransform_(n=n, coeff=fval, PP=PP, w=wt, quadType=qp%Gauss, &
                          ans=ans, tsize=tsize)

  CALL OK(tsize .EQ. n + 1_I4B, "tsize is n+1")
  CALL OK(ALL(ABS(ans(1:3) - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "coefficients with PP")
  CALL OK(ALL(ABS(ans(4:5) - unused) .LT. tol), &
          "entries after tsize are not changed")
END BLOCK

! Test 2: basis values PP are given at n+1 Lobatto points
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2, nips = 3
  REAL(DFP) :: pt(nips), wt(nips), fval(nips), PP(nips, n + 1), ans(0:n)
  INTEGER(I4B) :: tsize

  CALL LegendreQuadrature(n=nips, pt=pt, wt=wt, quadType=qp%GaussLobatto)
  PP = LegendreEvalAll(n=n, x=pt)
  fval = 1.0_DFP + 2.0_DFP * pt + 1.5_DFP * (3.0_DFP * pt**2 - 1.0_DFP)

  CALL LegendreTransform_(n=n, coeff=fval, PP=PP, w=wt, &
                          quadType=qp%GaussLobatto, ans=ans, tsize=tsize)
  CALL OK(ALL(ABS(ans - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "coefficients with PP at n+1 Lobatto points")
END BLOCK

! Test 3: f(x) = x*x on [0, 2].
! Here x = 1 + xi, hence f = 4/3 P0 + 2 P1 + 2/3 P2 in xi.
BLOCK
  INTEGER(I4B), PARAMETER :: n = 2
  REAL(DFP) :: ans(0:4), expected(0:n)
  INTEGER(I4B) :: tsize

  expected = [4.0_DFP / 3.0_DFP, 2.0_DFP, 2.0_DFP / 3.0_DFP]

  ans = unused
  CALL LegendreTransform_(n=n, f=f, quadType=qp%Gauss, x1=0.0_DFP, &
                          x2=2.0_DFP, ans=ans, tsize=tsize)

  CALL OK(tsize .EQ. n + 1_I4B, "tsize is n+1 for a function")
  CALL OK(ALL(ABS(ans(0:n) - expected) .LT. tol), &
          "coefficients of a function")
  CALL OK(ALL(ABS(ans(n + 1:) - unused) .LT. tol), &
          "entries after tsize are not changed for a function")
END BLOCK

CONTAINS

PURE FUNCTION SquareFunc(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION SquareFunc

END PROGRAM main
