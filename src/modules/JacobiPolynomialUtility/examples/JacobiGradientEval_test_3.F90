!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiGradientEval for alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGradientEval
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = -0.5_DFP
REAL(DFP), PARAMETER :: beta = -0.5_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP

! P_n^(-1/2,-1/2) = c_n T_n with c_2 = 3/8, c_3 = 5/16, so
! d/dx P_2 = 1.5 x and d/dx P_3 = 3.75 x^2 - 0.9375

! Test 1: scalar x, n = 2 and n = 3
BLOCK
  REAL(DFP) :: ans
  ans = JacobiGradientEval(n=2_I4B, alpha=alpha, beta=beta, x=x0)
  CALL OK(ABS(ans - 1.5_DFP * x0) .LT. tol, &
          "Scalar x, alpha=beta=-0.5, n=2")
  ans = JacobiGradientEval(n=3_I4B, alpha=alpha, beta=beta, x=x0)
  CALL OK(ABS(ans - (3.75_DFP * x0 * x0 - 0.9375_DFP)) .LT. tol, &
          "Scalar x, alpha=beta=-0.5, n=3")
END BLOCK

! Test 2: vector x, n = 2 and n = 3
BLOCK
  REAL(DFP) :: ans(3), x(3)
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = JacobiGradientEval(n=2_I4B, alpha=alpha, beta=beta, x=x)
  CALL OK(MAXVAL(ABS(ans - 1.5_DFP * x)) .LT. tol, &
          "Vector x, alpha=beta=-0.5, n=2")
  ans = JacobiGradientEval(n=3_I4B, alpha=alpha, beta=beta, x=x)
  CALL OK(MAXVAL(ABS(ans - (3.75_DFP * x * x - 0.9375_DFP))) .LT. tol, &
          "Vector x, alpha=beta=-0.5, n=3")
END BLOCK

END PROGRAM main
