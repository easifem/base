!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1Quadrature for every quadrature type and onlyInside

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP) :: x(n), w(n)

! Test 1: Gauss
CALL Chebyshev1Quadrature(n=n, pt=x, wt=w, quadType=qp%Gauss)
CALL OK(ABS(SUM(w) - pi) .LT. tol, "Gauss, degree 0")
CALL OK(ABS(SUM(w * x**6) - 5.0_DFP * pi / 16.0_DFP) .LT. tol, &
        "Gauss, degree 6")

! Test 2: Gauss-Lobatto
CALL Chebyshev1Quadrature(n=n, pt=x, wt=w, quadType=qp%GaussLobatto)
CALL OK(ABS(x(1) + 1.0_DFP) .LT. tol, "Lobatto, first node is -1")
CALL OK(ABS(x(n) - 1.0_DFP) .LT. tol, "Lobatto, last node is +1")
CALL OK(ABS(SUM(w * x**4) - 3.0_DFP * pi / 8.0_DFP) .LT. tol, &
        "Lobatto, degree 4")

! Test 3: left Gauss-Radau
CALL Chebyshev1Quadrature(n=n, pt=x, wt=w, quadType=qp%GaussRadauLeft)
CALL OK(ABS(x(1) + 1.0_DFP) .LT. tol, "RadauLeft, first node is -1")
CALL OK(ABS(SUM(w) - pi) .LT. tol, "RadauLeft, degree 0")
CALL OK(ABS(SUM(w * x**2) - pi / 2.0_DFP) .LT. tol, "RadauLeft, degree 2")

! Test 4: GaussRadau means left
BLOCK
  REAL(DFP) :: x2(n)
  CALL Chebyshev1Quadrature(n=n, pt=x2, quadType=qp%GaussRadau)
  CALL OK(MAXVAL(ABS(x2 - x)) .LT. tol, "GaussRadau equals RadauLeft")
END BLOCK

! Test 5: right Gauss-Radau
CALL Chebyshev1Quadrature(n=n, pt=x, wt=w, quadType=qp%GaussRadauRight)
CALL OK(ABS(x(n) - 1.0_DFP) .LT. tol, "RadauRight, last node is +1")
CALL OK(ABS(SUM(w) - pi) .LT. tol, "RadauRight, degree 0")
CALL OK(ABS(SUM(w * x**2) - pi / 2.0_DFP) .LT. tol, "RadauRight, degree 2")

! Test 6: onlyInside drops the endpoints and still returns n nodes
CALL Chebyshev1Quadrature(n=n, pt=x, wt=w, quadType=qp%GaussLobatto, &
                          onlyInside=.TRUE.)
CALL OK(MAXVAL(ABS(x)) .LT. 1.0_DFP - tol, "Lobatto inside, no endpoint")
CALL OK(MAXVAL(ABS(w - pi / 5.0_DFP)) .LT. tol, "Lobatto inside, weights")
CALL Chebyshev1Quadrature(n=n, pt=x, wt=w, quadType=qp%GaussRadauLeft, &
                          onlyInside=.TRUE.)
CALL OK(MINVAL(x) .GT. -1.0_DFP + tol, "RadauLeft inside, no endpoint")
CALL Chebyshev1Quadrature(n=n, pt=x, wt=w, quadType=qp%GaussRadauRight, &
                          onlyInside=.TRUE.)
CALL OK(MAXVAL(x) .LT. 1.0_DFP - tol, "RadauRight inside, no endpoint")
END PROGRAM main
