!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1InvTransform at one point, and a round trip

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1InvTransform
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Transform
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: scalar evaluation
BLOCK
  REAL(DFP), PARAMETER :: x = 0.3_DFP
  REAL(DFP) :: coeff(0:2), ans
  coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ans = Chebyshev1InvTransform(n=2_I4B, coeff=coeff, x=x)
  CALL OK(ABS(ans - (1.0_DFP + 2.0_DFP * x &
                     + 3.0_DFP * (2.0_DFP * x**2 - 1.0_DFP))) .LT. tol, &
          "scalar x")
END BLOCK

! Test 2: nodal values survive a Transform and InvTransform round trip
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: x(0:n), w(0:n), f(0:n), coeff(0:n), ans(0:n)
  CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, wt=w, quadType=qp%Gauss)
  f = EXP(x)
  coeff = Chebyshev1Transform(n=n, coeff=f, x=x, w=w, quadType=qp%Gauss)
  ans = Chebyshev1InvTransform(n=n, coeff=coeff, x=x)
  CALL OK(MAXVAL(ABS(ans - f)) .LT. tol, "Gauss round trip")
END BLOCK

! Test 3: the same round trip with Gauss-Lobatto nodes
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: x(0:n), w(0:n), f(0:n), coeff(0:n), ans(0:n)
  CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, wt=w, &
                            quadType=qp%GaussLobatto)
  f = EXP(x)
  coeff = Chebyshev1Transform(n=n, coeff=f, x=x, w=w, &
                              quadType=qp%GaussLobatto)
  ans = Chebyshev1InvTransform(n=n, coeff=coeff, x=x)
  CALL OK(MAXVAL(ABS(ans - f)) .LT. tol, "Gauss-Lobatto round trip")
END BLOCK
END PROGRAM main
