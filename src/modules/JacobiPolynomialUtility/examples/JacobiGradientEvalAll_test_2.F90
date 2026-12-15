!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiGradientEvalAll at one point and for alpha /= beta

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP

! Test 1: scalar x with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(3), expected(3)
  ans = JacobiGradientEvalAll(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x0)
  expected = [0.0_DFP, 1.5_DFP, 5.0_DFP * x0 + 1.0_DFP]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Scalar x, alpha=1, beta=0")
END BLOCK

! Test 2: vector x with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(3, 3), x(3)
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = JacobiGradientEvalAll(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans(:, 1))) .LT. tol, "Column of degree 0")
  CALL OK(MAXVAL(ABS(ans(:, 2) - 1.5_DFP)) .LT. tol, &
          "Column of degree 1")
  CALL OK(MAXVAL(ABS(ans(:, 3) - (5.0_DFP * x + 1.0_DFP))) .LT. tol, &
          "Column of degree 2")
END BLOCK

! Test 3: alpha = beta = -0.5
BLOCK
  REAL(DFP) :: ans(3), expected(3)
  ans = JacobiGradientEvalAll(n=2_I4B, alpha=-0.5_DFP, beta=-0.5_DFP, &
                              x=x0)
  expected = [0.0_DFP, 0.5_DFP, 1.5_DFP * x0]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Scalar x, alpha=beta=-0.5")
END BLOCK

END PROGRAM main
