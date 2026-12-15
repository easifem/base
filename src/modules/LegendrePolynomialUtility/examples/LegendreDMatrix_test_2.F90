!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreDMatrix at Lobatto points and for odd order

PROGRAM main
USE BaseType, ONLY: qp => TypeQuadratureOpt
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreDMatrix
USE LegendrePolynomialUtility, ONLY: LegendreQuadrature
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: Lobatto points, odd order
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3
  REAL(DFP) :: x(0:n), D(0:n, 0:n)

  CALL LegendreQuadrature(n=n + 1_I4B, pt=x, quadType=qp%GaussLobatto)
  D = LegendreDMatrix(n=n, x=x, quadType=qp%GaussLobatto)

  CALL OK(ALL(ABS(SUM(D, DIM=2)) .LT. tol), &
          "Lobatto, n=3, derivative of a constant is zero")
  CALL OK(ALL(ABS(MATMUL(D, x**3) - 3.0_DFP * x**2) .LT. tol), &
          "Lobatto, n=3, derivative of x**3")
  CALL OK(ABS(D(0, 0) + 3.0_DFP) .LT. tol .AND. &
          ABS(D(n, n) - 3.0_DFP) .LT. tol, &
          "Lobatto, n=3, corner entries are -n(n+1)/4 and n(n+1)/4")
END BLOCK

! Test 2: Lobatto points, even order
BLOCK
  INTEGER(I4B), PARAMETER :: n = 4
  REAL(DFP) :: x(0:n), D(0:n, 0:n)

  CALL LegendreQuadrature(n=n + 1_I4B, pt=x, quadType=qp%GaussLobatto)
  D = LegendreDMatrix(n=n, x=x, quadType=qp%GaussLobatto)

  CALL OK(ALL(ABS(SUM(D, DIM=2)) .LT. tol), &
          "Lobatto, n=4, derivative of a constant is zero")
  CALL OK(ALL(ABS(MATMUL(D, x**4) - 4.0_DFP * x**3) .LT. tol), &
          "Lobatto, n=4, derivative of x**4")
  CALL OK(ABS(D(0, 0) + 5.0_DFP) .LT. tol .AND. &
          ABS(D(n, n) - 5.0_DFP) .LT. tol, &
          "Lobatto, n=4, corner entries are -n(n+1)/4 and n(n+1)/4")
END BLOCK

! Test 3: Gauss points, odd order
BLOCK
  INTEGER(I4B), PARAMETER :: n = 3
  REAL(DFP) :: x(0:n), D(0:n, 0:n)

  CALL LegendreQuadrature(n=n + 1_I4B, pt=x, quadType=qp%Gauss)
  D = LegendreDMatrix(n=n, x=x, quadType=qp%Gauss)

  CALL OK(ALL(ABS(SUM(D, DIM=2)) .LT. tol), &
          "Gauss, n=3, derivative of a constant is zero")
  CALL OK(ALL(ABS(MATMUL(D, x**3) - 3.0_DFP * x**2) .LT. tol), &
          "Gauss, n=3, derivative of x**3")
END BLOCK

END PROGRAM main
