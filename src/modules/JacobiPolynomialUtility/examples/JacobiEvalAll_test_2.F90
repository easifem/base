!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiEvalAll at one point and for alpha /= beta

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP

! Test 1: scalar x with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(3), expected(3)
  ans = JacobiEvalAll(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x0)
  expected = [1.0_DFP, 1.5_DFP * x0 + 0.5_DFP, &
              2.5_DFP * x0 * x0 + x0 - 0.5_DFP]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Scalar x, alpha=1, beta=0")
END BLOCK

! Test 2: scalar x with n = 0
BLOCK
  REAL(DFP) :: ans(1)
  ans = JacobiEvalAll(n=0_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x0)
  CALL OK(ABS(ans(1) - 1.0_DFP) .LT. tol, "Scalar x, n=0")
END BLOCK

! Test 3: vector x with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(3, 3), x(3)
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = JacobiEvalAll(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans(:, 1) - 1.0_DFP)) .LT. tol, &
          "Vector x, column of degree 0")
  CALL OK(MAXVAL(ABS(ans(:, 2) - (1.5_DFP * x + 0.5_DFP))) .LT. tol, &
          "Vector x, alpha=1, beta=0, column of degree 1")
  CALL OK(MAXVAL(ABS(ans(:, 3) - (2.5_DFP * x * x + x - 0.5_DFP))) &
          .LT. tol, "Vector x, alpha=1, beta=0, column of degree 2")
END BLOCK

END PROGRAM main
