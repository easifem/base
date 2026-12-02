!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiGradientEval for alpha /= beta and alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGradientEval
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: low degrees, n = 0 and n = 1
BLOCK
  REAL(DFP) :: ans(3)
  ans = JacobiGradientEval(n=0_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans)) .LT. tol, "n=0")
  ans = JacobiGradientEval(n=1_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans - 1.5_DFP)) .LT. tol, "n=1")
END BLOCK

! Test 2: n = 2 with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans = JacobiGradientEval(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans - (5.0_DFP * x + 1.0_DFP))) .LT. tol, &
          "Vector x, n=2, alpha=1, beta=0")
  ans0 = JacobiGradientEval(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                            x=0.3_DFP)
  CALL OK(ABS(ans0 - 2.5_DFP) .LT. tol, &
          "Scalar x, n=2, alpha=1, beta=0")
END BLOCK

! Test 3: n = 2 with alpha = beta = -0.5
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans = JacobiGradientEval(n=2_I4B, alpha=-0.5_DFP, beta=-0.5_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans - 1.5_DFP * x)) .LT. tol, &
          "Vector x, n=2, alpha=beta=-0.5")
  ans0 = JacobiGradientEval(n=2_I4B, alpha=-0.5_DFP, beta=-0.5_DFP, &
                            x=0.3_DFP)
  CALL OK(ABS(ans0 - 0.45_DFP) .LT. tol, &
          "Scalar x, n=2, alpha=beta=-0.5")
END BLOCK

END PROGRAM main
