!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Build the polynomials with GetChebyshev1RecurrenceCoeff2

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalAll
USE Chebyshev1PolynomialUtility, ONLY: GetChebyshev1RecurrenceCoeff2
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x = 0.3_DFP
INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP) :: A(0:n - 1), B(0:n - 1), C(0:n - 1), p(0:n), expected(0:n)
INTEGER(I4B) :: ii

CALL GetChebyshev1RecurrenceCoeff2(n=n, A=A, B=B, C=C)
expected = Chebyshev1EvalAll(n=n, x=x)

! Test 1: degrees 2 to n follow from degrees 0 and 1
p(0) = 1.0_DFP
p(1) = x
DO ii = 1, n - 1
  p(ii + 1) = (A(ii) * x + B(ii)) * p(ii) - C(ii) * p(ii - 1)
END DO
CALL OK(MAXVAL(ABS(p - expected)) .LT. tol, "degrees 2 to n")

! Test 2: index 0 gives degree one, with the degree -1 polynomial zero
CALL OK(ABS(A(0) * x + B(0) - expected(1)) .LT. tol, "degree 1")
END PROGRAM main
