!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1GaussRadauQuadrature weights with the left endpoint

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GaussRadauQuadrature
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: pi
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP) :: x(n + 1), w(n + 1)

CALL Chebyshev1GaussRadauQuadrature(a=-1.0_DFP, n=n, pt=x, wt=w)

! Test 1: the left endpoint is the first node
CALL OK(ABS(x(1) + 1.0_DFP) .LT. tol, "first node is -1")

! Test 2: exact weights [pi/5, 2 pi/5, 2 pi/5]
CALL OK(ABS(w(1) - pi / 5.0_DFP) .LT. tol, "endpoint weight")
CALL OK(MAXVAL(ABS(w(2:) - 2.0_DFP * pi / 5.0_DFP)) .LT. tol, &
        "interior weights")

! Test 3: moments up to degree 2n
CALL OK(ABS(SUM(w) - pi) .LT. tol, "degree 0")
CALL OK(ABS(SUM(w * x)) .LT. tol, "degree 1")
CALL OK(ABS(SUM(w * x**4) - 3.0_DFP * pi / 8.0_DFP) .LT. tol, "degree 4")
END PROGRAM main
