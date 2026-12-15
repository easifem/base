!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiDMatrix at GaussLobatto points and for alpha /= beta

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Gauss
USE GlobalData, ONLY: GaussLobatto
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiDMatrix
USE JacobiPolynomialUtility, ONLY: JacobiQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: x(0:n), D(0:n, 0:n)

! Test 1: GaussLobatto with alpha = beta = 0, derivative of a cubic
CALL JacobiQuadrature(n=n + 1, alpha=0.0_DFP, beta=0.0_DFP, pt=x, &
                      quadType=GaussLobatto)
D = JacobiDMatrix(n=n, alpha=0.0_DFP, beta=0.0_DFP, x=x, &
                  quadType=GaussLobatto)
CALL OK(MAXVAL(ABS(MATMUL(D, x**3) - 3.0_DFP * x**2)) .LT. tol, &
        "GaussLobatto, alpha=beta=0")

! Test 2: GaussLobatto with alpha = 1, beta = 0.5
CALL JacobiQuadrature(n=n + 1, alpha=1.0_DFP, beta=0.5_DFP, pt=x, &
                      quadType=GaussLobatto)
D = JacobiDMatrix(n=n, alpha=1.0_DFP, beta=0.5_DFP, x=x, &
                  quadType=GaussLobatto)
CALL OK(MAXVAL(ABS(MATMUL(D, x**3) - 3.0_DFP * x**2)) .LT. tol, &
        "GaussLobatto, alpha=1, beta=0.5")

! Test 3: Gauss with alpha = beta = 0.5
CALL JacobiQuadrature(n=n + 1, alpha=0.5_DFP, beta=0.5_DFP, pt=x, &
                      quadType=Gauss)
D = JacobiDMatrix(n=n, alpha=0.5_DFP, beta=0.5_DFP, x=x, &
                  quadType=Gauss)
CALL OK(MAXVAL(ABS(MATMUL(D, x**3) - 3.0_DFP * x**2)) .LT. tol, &
        "Gauss, alpha=beta=0.5")

! Test 4: Gauss with alpha = 1, beta = 0.5
CALL JacobiQuadrature(n=n + 1, alpha=1.0_DFP, beta=0.5_DFP, pt=x, &
                      quadType=Gauss)
D = JacobiDMatrix(n=n, alpha=1.0_DFP, beta=0.5_DFP, x=x, &
                  quadType=Gauss)
CALL OK(MAXVAL(ABS(MATMUL(D, x**3) - 3.0_DFP * x**2)) .LT. tol, &
        "Gauss, alpha=1, beta=0.5")

END PROGRAM main
