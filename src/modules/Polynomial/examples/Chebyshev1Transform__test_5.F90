!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1Transform_ from nodal values with more points than
!          n + 1, with n = 0 and with a Radau type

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
INTEGER(I4B) :: tsize

! f = T1 + T3 = 4 x**3 - 2 x

! Test 1: six Gauss points, n = 3
BLOCK
  REAL(DFP) :: x(0:5), ans(0:n)
  CALL Chebyshev1Quadrature(n=6_I4B, pt=x, quadType=qp%Gauss)
  CALL Chebyshev1Transform_(n=n, coeff=4.0_DFP * x**3 - 2.0_DFP * x, &
                            quadType=qp%Gauss, ans=ans, tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "6 Gauss points, n=3")
END BLOCK

! Test 2: six Gauss-Lobatto points, n = 3
BLOCK
  REAL(DFP) :: x(0:5), ans(0:n)
  CALL Chebyshev1Quadrature(n=6_I4B, pt=x, quadType=qp%GaussLobatto)
  CALL Chebyshev1Transform_(n=n, coeff=4.0_DFP * x**3 - 2.0_DFP * x, &
                            quadType=qp%GaussLobatto, ans=ans, tsize=tsize)
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "6 Gauss-Lobatto points, n=3")
END BLOCK

! Test 3: n = 0, one Gauss point and two Gauss-Lobatto points
BLOCK
  REAL(DFP) :: x1(0:0), x2(0:1), ans(0:0)
  CALL Chebyshev1Quadrature(n=1_I4B, pt=x1, quadType=qp%Gauss)
  CALL Chebyshev1Transform_(n=0_I4B, coeff=0.0_DFP * x1 + 2.0_DFP, &
                            quadType=qp%Gauss, ans=ans, tsize=tsize)
  CALL OK(ABS(ans(0) - 2.0_DFP) .LT. tol, "n=0, Gauss")
  CALL Chebyshev1Quadrature(n=2_I4B, pt=x2, quadType=qp%GaussLobatto)
  CALL Chebyshev1Transform_(n=0_I4B, coeff=0.0_DFP * x2 + 2.0_DFP, &
                            quadType=qp%GaussLobatto, ans=ans, tsize=tsize)
  CALL OK(ABS(ans(0) - 2.0_DFP) .LT. tol, "n=0, Gauss-Lobatto")
END BLOCK

! Test 4: a Radau type is not supported, the result is zero
BLOCK
  REAL(DFP) :: x(0:n), ans(0:n)
  CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, quadType=qp%GaussRadauLeft)
  ans = 99.0_DFP
  CALL Chebyshev1Transform_(n=n, coeff=x, quadType=qp%GaussRadauLeft, &
                            ans=ans, tsize=tsize)
  CALL OK(ALL(ans .EQ. 0.0_DFP), "GaussRadauLeft, zero")
END BLOCK
END PROGRAM main
