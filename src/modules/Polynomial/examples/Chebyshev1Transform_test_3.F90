!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1Transform from nodal values only

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Transform
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP) :: x(0:n), ans(0:n)

! Test 1: Gauss nodes, even function T2
CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, quadType=qp%Gauss)
ans = Chebyshev1Transform(n=n, coeff=2.0_DFP * x * x - 1.0_DFP, &
                          quadType=qp%Gauss)
CALL OK(MAXVAL(ABS(ans - [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP])) .LT. tol, &
        "Gauss, T2")

! Test 2: Gauss nodes, odd function T1
ans = Chebyshev1Transform(n=n, coeff=x, quadType=qp%Gauss)
CALL OK(MAXVAL(ABS(ans - [0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP])) .LT. tol, &
        "Gauss, T1")

! Test 3: Gauss-Lobatto nodes, constant function
CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, quadType=qp%GaussLobatto)
ans = Chebyshev1Transform(n=n, coeff=0.0_DFP * x + 1.0_DFP, &
                          quadType=qp%GaussLobatto)
CALL OK(MAXVAL(ABS(ans - [1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP])) .LT. tol, &
        "Gauss-Lobatto, constant")

! Test 4: Gauss-Lobatto nodes, odd function T1
ans = Chebyshev1Transform(n=n, coeff=x, quadType=qp%GaussLobatto)
CALL OK(MAXVAL(ABS(ans - [0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP])) .LT. tol, &
        "Gauss-Lobatto, T1")
END PROGRAM main
