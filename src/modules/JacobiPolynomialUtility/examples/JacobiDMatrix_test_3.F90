!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiDMatrix at Gauss points for alpha /= beta

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiDMatrix
USE JacobiPolynomialUtility, ONLY: JacobiQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-9_DFP
REAL(DFP), PARAMETER :: alpha = 2.0_DFP
REAL(DFP), PARAMETER :: beta = 0.0_DFP
REAL(DFP) :: x(0:n), D(0:n, 0:n)

CALL JacobiQuadrature(n=n + 1, alpha=alpha, beta=beta, pt=x, &
                      quadType=Gauss)
D = JacobiDMatrix(n=n, alpha=alpha, beta=beta, x=x, quadType=Gauss)

! Test 1: derivative of a constant is zero (row sums vanish)
CALL OK(MAXVAL(ABS(SUM(D, dim=2))) .LT. tol, &
        "Gauss, alpha=2, beta=0, row sums are zero")

! Test 2: derivative of a polynomial of degree n is exact
CALL OK(MAXVAL(ABS(MATMUL(D, 1.0_DFP + x + x**2 + x**4) &
                   - (1.0_DFP + 2.0_DFP * x + 4.0_DFP * x**3))) .LT. tol, &
        "Gauss, alpha=2, beta=0, derivative of 1+x+x^2+x^4")

END PROGRAM main
