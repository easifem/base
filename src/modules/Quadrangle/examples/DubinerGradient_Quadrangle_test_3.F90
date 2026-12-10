!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing the y derivative of DubinerGradient_Quadrangle against
! exact values at order 2, also on the edges y = -1 and y = 1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadrangleInterpolationUtility, ONLY: DubinerGradient_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: order = 2, np = 4, nb = 6
REAL(DFP) :: xij(2, np), x(np), y(np), g(np, nb, 2)

x = [0.2_DFP, -0.3_DFP, 0.7_DFP, -0.6_DFP]
y = [-0.4_DFP, 0.5_DFP, -1.0_DFP, 1.0_DFP]
xij(1, :) = x
xij(2, :) = y

g = DubinerGradient_Quadrangle(order=order, xij=xij)

! Test 1: k1 = 0, the functions are the Jacobi polynomials P_k2^(1,0)(y)
BLOCK
  CALL OK(MAXVAL(ABS(g(:, 1, 2))) .LT. tol, "k1=0, k2=0: d/dy = 0")
  CALL OK(MAXVAL(ABS(g(:, 2, 2) - 1.5_DFP)) .LT. tol, &
          "k1=0, k2=1: d/dy = 1.5")
  CALL OK(MAXVAL(ABS(g(:, 3, 2) - (1.0_DFP + 5.0_DFP * y))) .LT. tol, &
          "k1=0, k2=2: d/dy = 1 + 5y")
END BLOCK

! Test 2: k1 = 1
BLOCK
  CALL OK(MAXVAL(ABS(g(:, 4, 2) + 0.5_DFP * x)) .LT. tol, &
          "k1=1, k2=0: d/dy = -x / 2")
  CALL OK(MAXVAL(ABS(g(:, 5, 2) - x * (0.5_DFP - 2.5_DFP * y))) .LT. tol, &
          "k1=1, k2=1: d/dy = x (1 - 5y) / 2")
END BLOCK

! Test 3: k1 = 2
BLOCK
  REAL(DFP) :: expected(np)

  expected = -0.25_DFP * (3.0_DFP * x**2 - 1.0_DFP) * (1.0_DFP - y)
  CALL OK(MAXVAL(ABS(g(:, 6, 2) - expected)) .LT. tol, &
          "k1=2, k2=0: d/dy = -P_2(x) (1 - y) / 2")
END BLOCK

END PROGRAM main
