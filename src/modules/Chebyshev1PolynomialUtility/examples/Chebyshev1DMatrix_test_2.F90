!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Chebyshev1DMatrix at Gauss-Lobatto nodes and odd Gauss orders

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1DMatrix
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1Quadrature
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: Gauss-Lobatto nodes, odd order
CALL CheckCubic(n=3_I4B, quadType=qp%GaussLobatto, &
                label="Gauss-Lobatto, n=3")

! Test 2: Gauss-Lobatto nodes, even order
CALL CheckCubic(n=4_I4B, quadType=qp%GaussLobatto, &
                label="Gauss-Lobatto, n=4")

! Test 3: Gauss nodes, odd order
CALL CheckCubic(n=3_I4B, quadType=qp%Gauss, label="Gauss, n=3")

! Test 4: Gauss nodes, even order
CALL CheckCubic(n=4_I4B, quadType=qp%Gauss, label="Gauss, n=4")

! Test 5: smallest Gauss-Lobatto order
BLOCK
  REAL(DFP) :: x(0:1), D(0:1, 0:1), expected(0:1, 0:1)
  CALL Chebyshev1Quadrature(n=2_I4B, pt=x, quadType=qp%GaussLobatto)
  D = Chebyshev1DMatrix(n=1_I4B, x=x, quadType=qp%GaussLobatto)
  expected(:, 0) = -0.5_DFP
  expected(:, 1) = 0.5_DFP
  CALL OK(MAXVAL(ABS(D - expected)) .LT. 1.0E-10_DFP, &
          "Gauss-Lobatto, n=1")
END BLOCK

CONTAINS

SUBROUTINE CheckCubic(n, quadType, label)
  INTEGER(I4B), INTENT(IN) :: n
  INTEGER(I4B), INTENT(IN) :: quadType
  CHARACTER(*), INTENT(IN) :: label
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  REAL(DFP) :: x(0:n), D(0:n, 0:n), f(0:n)
  CALL Chebyshev1Quadrature(n=n + 1_I4B, pt=x, quadType=quadType)
  D = Chebyshev1DMatrix(n=n, x=x, quadType=quadType)
  f = MATMUL(D, x**3)
  CALL OK(MAXVAL(ABS(f - 3.0_DFP * x**2)) .LT. tol, label//", cubic")
  f = SUM(D, DIM=2)
  CALL OK(MAXVAL(ABS(f)) .LT. tol, label//", rows sum to zero")
END SUBROUTINE CheckCubic

END PROGRAM main
