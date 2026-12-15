!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1Transform_ with a point buffer longer than coeff

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Transform_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: expected(0:n) = [0.0_DFP, 1.0_DFP, 1.0_DFP]
REAL(DFP) :: x(0:4), w(0:4), coeff(0:n), ans(0:n)
INTEGER(I4B) :: tsize

! f = T1 + T2 = 2 x**2 + x - 1

! Test 1: x and w hold 5 entries, coeff 3; only the first 3 points count
x = 99.0_DFP
w = 99.0_DFP
CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x(0:n), wt=w(0:n), &
                          quadType=qp%Gauss)
coeff = 2.0_DFP * x(0:n)**2 + x(0:n) - 1.0_DFP
ans = 0.0_DFP
CALL Chebyshev1Transform_(n=n, coeff=coeff, x=x, w=w, quadType=qp%Gauss, &
                          ans=ans, tsize=tsize)
CALL OK(tsize .EQ. n + 1, "tsize")
CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "3 of 5 points, n=2")
END PROGRAM main
