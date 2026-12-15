!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: LobattoTransform_ with precomputed values of the polynomials

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE LobattoPolynomialUtility, ONLY: LobattoEvalAll
USE LobattoPolynomialUtility, ONLY: LobattoTransform_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 4_I4B, nips = 7_I4B
REAL(DFP), PARAMETER :: exact(0:n) = &
  [2.0_DFP, -1.0_DFP, 0.5_DFP, 3.0_DFP, -0.25_DFP]
REAL(DFP) :: x(nips), w(nips), PP(nips, n + 1), coeff(nips)

! Test 1: Gauss points recover the coefficients of a polynomial
BLOCK
  REAL(DFP) :: c(0:n)
  INTEGER(I4B) :: tsize

  CALL LegendreQuadrature(n=nips, pt=x, wt=w, quadType=Gauss)
  PP = LobattoEvalAll(n=n, x=x)
  coeff = MATMUL(PP, exact)
  CALL LobattoTransform_(n=n, coeff=coeff, PP=PP, w=w, quadType=Gauss, &
                         ans=c, tsize=tsize)
  CALL OK(tsize .EQ. n + 1_I4B, "tsize is n+1")
  CALL OK(MAXVAL(ABS(c - exact)) .LT. tol, &
          "Gauss: coefficients of a polynomial of degree 4")
END BLOCK

! Test 2: Gauss-Lobatto points recover the same coefficients
BLOCK
  REAL(DFP) :: c(0:n)
  INTEGER(I4B) :: tsize

  CALL LegendreQuadrature(n=nips, pt=x, wt=w, quadType=GaussLobatto)
  PP = LobattoEvalAll(n=n, x=x)
  coeff = MATMUL(PP, exact)
  CALL LobattoTransform_(n=n, coeff=coeff, PP=PP, w=w, &
                         quadType=GaussLobatto, ans=c, tsize=tsize)
  CALL OK(MAXVAL(ABS(c - exact)) .LT. tol, &
          "GaussLobatto: coefficients of a polynomial of degree 4")
END BLOCK

! Test 3: entries of ans after the active range are not changed
BLOCK
  REAL(DFP) :: c(0:n + 2)
  INTEGER(I4B) :: tsize

  c = -99.0_DFP
  CALL LobattoTransform_(n=n, coeff=coeff, PP=PP, w=w, &
                         quadType=GaussLobatto, ans=c, tsize=tsize)
  CALL OK(MAXVAL(ABS(c(0:n) - exact)) .LT. tol, &
          "ans longer than n+1: active entries")
  CALL OK(ALL(c(n + 1:) .EQ. -99.0_DFP), &
          "ans longer than n+1: other entries are not changed")
END BLOCK

! Test 4: PP overload and x overload give the same coefficients
BLOCK
  REAL(DFP) :: c1(0:n), c2(0:n)
  INTEGER(I4B) :: tsize

  coeff = EXP(x)
  CALL LobattoTransform_(n=n, coeff=coeff, PP=PP, w=w, &
                         quadType=GaussLobatto, ans=c1, tsize=tsize)
  CALL LobattoTransform_(n=n, coeff=coeff, x=x, w=w, &
                         quadType=GaussLobatto, ans=c2, tsize=tsize)
  CALL OK(MAXVAL(ABS(c1 - c2)) .LT. tol, "PP and x overloads agree")
END BLOCK

! Test 5: n = 0 has one mode, (1-x)/2
BLOCK
  REAL(DFP) :: c(0:0)
  INTEGER(I4B) :: tsize

  coeff = 3.0_DFP * 0.5_DFP * (1.0_DFP - x)
  CALL LobattoTransform_(n=0_I4B, coeff=coeff, PP=PP(:, 1:1), w=w, &
                         quadType=GaussLobatto, ans=c, tsize=tsize)
  CALL OK(tsize .EQ. 1_I4B, "n=0: tsize is 1")
  CALL OK(ABS(c(0) - 3.0_DFP) .LT. tol, "n=0: coefficient")
END BLOCK

END PROGRAM main
