!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiGradientEvalAll for alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = -0.5_DFP
REAL(DFP), PARAMETER :: beta = -0.5_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP

! P_n^(-1/2,-1/2) = c_n T_n, so the derivatives of degree 0 to 3 are
! 0, 0.5, 1.5 x and 3.75 x^2 - 0.9375

! Test 1: scalar x, n = 3
BLOCK
  REAL(DFP) :: ans(4), expected(4)
  ans = JacobiGradientEvalAll(n=3_I4B, alpha=alpha, beta=beta, x=x0)
  expected = [0.0_DFP, 0.5_DFP, 1.5_DFP * x0, &
              3.75_DFP * x0 * x0 - 0.9375_DFP]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Scalar x, alpha=beta=-0.5, n=3")
END BLOCK

! Test 2: vector x, n = 3
BLOCK
  REAL(DFP) :: ans(3, 4), x(3)
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = JacobiGradientEvalAll(n=3_I4B, alpha=alpha, beta=beta, x=x)
  CALL OK(MAXVAL(ABS(ans(:, 1))) .LT. tol, &
          "Vector x, column of degree 0")
  CALL OK(MAXVAL(ABS(ans(:, 2) - 0.5_DFP)) .LT. tol, &
          "Vector x, column of degree 1")
  CALL OK(MAXVAL(ABS(ans(:, 3) - 1.5_DFP * x)) .LT. tol, &
          "Vector x, column of degree 2")
  CALL OK(MAXVAL(ABS(ans(:, 4) - (3.75_DFP * x * x - 0.9375_DFP))) &
          .LT. tol, "Vector x, column of degree 3")
END BLOCK

END PROGRAM main
