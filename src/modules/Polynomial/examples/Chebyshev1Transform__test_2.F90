!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1Transform_ with precomputed values and with a callback

PROGRAM main
USE BaseType, ONLY: iface_1DFunction
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalAll_
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Transform_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: mark = -99.0_DFP
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP) :: expected(0:n)

expected = [0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: precomputed polynomial values, more points than modes
BLOCK
  INTEGER(I4B), PARAMETER :: nips = 5
  REAL(DFP) :: x(nips), w(nips), PP(nips, n + 1), ans(0:n + 1)
  INTEGER(I4B) :: nrow, ncol, tsize
  CALL Chebyshev1Quadrature(n=nips, pt=x, wt=w, quadType=qp%Gauss)
  CALL Chebyshev1EvalAll_(n=n, x=x, ans=PP, nrow=nrow, ncol=ncol)
  ans = mark
  CALL Chebyshev1Transform_(n=n, coeff=x * x, PP=PP, w=w, &
                            quadType=qp%Gauss, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. n + 1, "PP: tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(0:n) - expected)) .LT. tol, "PP: Gauss modes")
  CALL OK(ans(n + 1) .EQ. mark, "PP: unused entry is untouched")
END BLOCK

! Test 2: precomputed values at n+1 Gauss-Lobatto points
BLOCK
  REAL(DFP) :: x(n + 1), w(n + 1), PP(n + 1, n + 1), ans(0:n)
  INTEGER(I4B) :: nrow, ncol, tsize
  CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, wt=w, &
                            quadType=qp%GaussLobatto)
  CALL Chebyshev1EvalAll_(n=n, x=x, ans=PP, nrow=nrow, ncol=ncol)
  CALL Chebyshev1Transform_(n=n, coeff=x * x, PP=PP, w=w, &
                            quadType=qp%GaussLobatto, ans=ans, tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "PP: Gauss-Lobatto modes")
END BLOCK

! Test 3: callback function
BLOCK
  PROCEDURE(iface_1DFunction), POINTER :: f
  REAL(DFP) :: ans(0:n + 1)
  INTEGER(I4B) :: tsize
  f => Square
  ans = mark
  CALL Chebyshev1Transform_(n=n, f=f, quadType=qp%Gauss, x1=-1.0_DFP, &
                            x2=1.0_DFP, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. n + 1, "callback: tsize is n+1")
  CALL OK(MAXVAL(ABS(ans(0:n) - expected)) .LT. tol, "callback: modes")
  CALL OK(ans(n + 1) .EQ. mark, "callback: unused entry is untouched")
END BLOCK

CONTAINS

PURE FUNCTION Square(x) RESULT(y)
  REAL(DFP), INTENT(IN) :: x
  REAL(DFP) :: y
  y = x * x
END FUNCTION Square

END PROGRAM main
