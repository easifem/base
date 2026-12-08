!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiTransform_ with polynomial values and with a
!          function

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEval
USE JacobiPolynomialUtility, ONLY: JacobiQuadrature
USE JacobiPolynomialUtility, ONLY: JacobiTransform_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: alpha = 1.0_DFP, beta = 0.0_DFP
REAL(DFP), PARAMETER :: filler = -99.0_DFP

! Test 1: polynomial values at more than n + 1 Gauss points
BLOCK
  INTEGER(I4B), PARAMETER :: nips = 4
  REAL(DFP) :: ans(0:4), x(0:nips - 1), w(0:nips - 1)
  REAL(DFP) :: coeff(0:nips - 1), PP(0:nips - 1, 0:n)
  INTEGER(I4B) :: tsize, jj
  CALL JacobiQuadrature(n=nips, alpha=alpha, beta=beta, pt=x, wt=w, &
                        quadType=Gauss)
  DO jj = 0, n
    PP(:, jj) = JacobiEval(n=jj, alpha=alpha, beta=beta, x=x)
  END DO
  coeff = 1.0_DFP - 2.0_DFP * PP(:, 1) + 3.0_DFP * PP(:, 2)
  ans = filler
  CALL JacobiTransform_(n=n, alpha=alpha, beta=beta, coeff=coeff, &
                        PP=PP, w=w, quadType=Gauss, ans=ans, &
                        tsize=tsize)
  CALL OK(tsize .EQ. n + 1, "PP, tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(0:n) - [1.0_DFP, -2.0_DFP, 3.0_DFP])) &
          .LT. tol, "PP, Gauss, alpha=1, beta=0")
  CALL OK(ALL(ans(n + 1:) .EQ. filler), &
          "PP, entries after tsize are not changed")
END BLOCK

! Test 2: polynomial values at n + 1 GaussLobatto points
BLOCK
  REAL(DFP) :: ans(0:n), x(0:n), w(0:n), PP(0:n, 0:n)
  INTEGER(I4B) :: tsize, jj
  CALL JacobiQuadrature(n=n + 1, alpha=alpha, beta=beta, pt=x, wt=w, &
                        quadType=GaussLobatto)
  DO jj = 0, n
    PP(:, jj) = JacobiEval(n=jj, alpha=alpha, beta=beta, x=x)
  END DO
  CALL JacobiTransform_(n=n, alpha=alpha, beta=beta, coeff=PP(:, 2), &
                        PP=PP, w=w, quadType=GaussLobatto, ans=ans, &
                        tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - [0.0_DFP, 0.0_DFP, 1.0_DFP])) .LT. tol, &
          "PP, GaussLobatto, alpha=1, beta=0")
END BLOCK

! Test 3: f(x) = x**2 on [0, 2]
BLOCK
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(0:n), expected(0:n)
  INTEGER(I4B) :: tsize
  f => Square
  expected = [2.0_DFP / 3.0_DFP, 16.0_DFP / 15.0_DFP, 0.4_DFP]
  CALL JacobiTransform_(n=n, alpha=alpha, beta=beta, f=f, &
                        quadType=Gauss, x1=0.0_DFP, x2=2.0_DFP, &
                        ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. n + 1, "Function, tsize is n+1")
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Function, Gauss, alpha=1, beta=0")
END BLOCK

CONTAINS

PURE FUNCTION Square(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: ans
  ans = x * x
END FUNCTION Square

END PROGRAM main
