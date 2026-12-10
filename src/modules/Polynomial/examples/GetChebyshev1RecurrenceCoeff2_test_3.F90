!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: GetChebyshev1RecurrenceCoeff2 gives A(0)=1, so the recurrence
! starts at index 0

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalAll
USE Chebyshev1PolynomialUtility, ONLY: GetChebyshev1RecurrenceCoeff2
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x = -0.7_DFP
INTEGER(I4B), PARAMETER :: n = 5
REAL(DFP) :: A(0:n - 1), B(0:n - 1), C(0:n - 1)
REAL(DFP) :: p(-1:n), expected(0:n)
INTEGER(I4B) :: ii

CALL GetChebyshev1RecurrenceCoeff2(n=n, A=A, B=B, C=C)
expected = Chebyshev1EvalAll(n=n, x=x)

! Test 1: A(0) is 1 and A(1:) is 2
CALL OK(ABS(A(0) - 1.0_DFP) .LT. tol, "A(0) = 1")
CALL OK(MAXVAL(ABS(A(1:) - 2.0_DFP)) .LT. tol, "A(1:) = 2")

! Test 2: the recurrence from index 0, with T_{-1} = 0, gives T_0 to T_n
p(-1) = 0.0_DFP
p(0) = 1.0_DFP
DO ii = 0, n - 1
  p(ii + 1) = (A(ii) * x + B(ii)) * p(ii) - C(ii) * p(ii - 1)
END DO
CALL OK(MAXVAL(ABS(p(0:n) - expected)) .LT. tol, "degrees 0 to n")
END PROGRAM main
