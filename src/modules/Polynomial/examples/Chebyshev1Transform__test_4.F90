!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1Transform_ gives odd coefficients the right sign

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Transform_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: expected(0:n) = [0.0_DFP, 1.0_DFP, &
                                         0.0_DFP, 1.0_DFP]
REAL(DFP) :: x(0:n), ans(0:n), f(0:n)
INTEGER(I4B) :: tsize

! f = T1 + T3 = 4 x**3 - 2 x

! Test 1: Gauss nodes of Chebyshev1Quadrature
CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, quadType=qp%Gauss)
f = 4.0_DFP * x**3 - 2.0_DFP * x
CALL Chebyshev1Transform_(n=n, coeff=f, quadType=qp%Gauss, ans=ans, &
                          tsize=tsize)
CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "Gauss, T1 + T3")

! Test 2: Gauss-Lobatto nodes of Chebyshev1Quadrature
CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, quadType=qp%GaussLobatto)
f = 4.0_DFP * x**3 - 2.0_DFP * x
CALL Chebyshev1Transform_(n=n, coeff=f, quadType=qp%GaussLobatto, &
                          ans=ans, tsize=tsize)
CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "Gauss-Lobatto, T1 + T3")
END PROGRAM main
