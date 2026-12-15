!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1GaussRadauQuadrature with the right endpoint

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GaussRadauQuadrature
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP) :: x(n + 1), w(n + 1), x2(n + 1)

CALL Chebyshev1GaussRadauQuadrature(a=1.0_DFP, n=n, pt=x, wt=w)

! Test 1: the right endpoint is the last node
CALL OK(ABS(x(n + 1) - 1.0_DFP) .LT. tol, "last node is +1")
CALL OK(ALL(x(2:) .GT. x(:n)), "nodes increase")

! Test 2: exact weights, half weight at the endpoint
CALL OK(ABS(w(n + 1) - pi / 5.0_DFP) .LT. tol, "endpoint weight")
CALL OK(MAXVAL(ABS(w(:n) - 2.0_DFP * pi / 5.0_DFP)) .LT. tol, &
        "interior weights")

! Test 3: moments up to degree 2n
CALL OK(ABS(SUM(w) - pi) .LT. tol, "degree 0")
CALL OK(ABS(SUM(w * x)) .LT. tol, "degree 1")
CALL OK(ABS(SUM(w * x**2) - pi / 2.0_DFP) .LT. tol, "degree 2")
CALL OK(ABS(SUM(w * x**4) - 3.0_DFP * pi / 8.0_DFP) .LT. tol, "degree 4")

! Test 4: nodes without weights
CALL Chebyshev1GaussRadauQuadrature(a=1.0_DFP, n=n, pt=x2)
CALL OK(MAXVAL(ABS(x2 - x)) .LT. tol, "nodes do not depend on wt")
END PROGRAM main
