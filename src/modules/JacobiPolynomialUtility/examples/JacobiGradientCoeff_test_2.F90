!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiGradientCoeff for alpha /= beta and
!          alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEvalSum
USE JacobiPolynomialUtility, ONLY: JacobiGradientCoeff
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: n = 0, the derivative of a constant is zero
BLOCK
  REAL(DFP) :: ans(0:0)
  ans = JacobiGradientCoeff(n=0_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                            coeff=[2.0_DFP])
  CALL OK(ABS(ans(0)) .LT. tol, "n=0")
END BLOCK

! Test 2: n = 2 with alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(0:2), expected(0:2)
  ans = JacobiGradientCoeff(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                            coeff=[0.0_DFP, 0.0_DFP, 1.0_DFP])
  expected = [-2.0_DFP / 3.0_DFP, 10.0_DFP / 3.0_DFP, 0.0_DFP]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "n=2, alpha=1, beta=0")
END BLOCK

! Test 3: the new coefficients give the derivative at a point
BLOCK
  REAL(DFP) :: coeff(0:4), ans(0:4), y1, y2
  coeff = [1.0_DFP, -2.0_DFP, 3.0_DFP, 0.5_DFP, -0.25_DFP]
  ans = JacobiGradientCoeff(n=4_I4B, alpha=1.0_DFP, beta=0.5_DFP, &
                            coeff=coeff)
  y1 = JacobiEvalSum(n=4_I4B, alpha=1.0_DFP, beta=0.5_DFP, x=0.3_DFP, &
                     coeff=ans)
  y2 = JacobiGradientEvalSum(n=4_I4B, alpha=1.0_DFP, beta=0.5_DFP, &
                             x=0.3_DFP, coeff=coeff)
  CALL OK(ABS(y1 - y2) .LT. tol, "n=4, agrees with JacobiGradientEvalSum")
  CALL OK(ABS(ans(4)) .LT. tol, "The last coefficient is zero")
END BLOCK

! Test 4: n = 1 and n = 2 with alpha = beta = -0.5
BLOCK
  REAL(DFP) :: ans1(0:1), ans2(0:2)
  ans1 = JacobiGradientCoeff(n=1_I4B, alpha=-0.5_DFP, beta=-0.5_DFP, &
                             coeff=[0.0_DFP, 1.0_DFP])
  CALL OK(MAXVAL(ABS(ans1 - [0.5_DFP, 0.0_DFP])) .LT. tol, &
          "n=1, alpha=beta=-0.5")
  ans2 = JacobiGradientCoeff(n=2_I4B, alpha=-0.5_DFP, beta=-0.5_DFP, &
                             coeff=[0.0_DFP, 0.0_DFP, 1.0_DFP])
  CALL OK(MAXVAL(ABS(ans2 - [0.0_DFP, 3.0_DFP, 0.0_DFP])) .LT. tol, &
          "n=2, alpha=beta=-0.5")
END BLOCK

END PROGRAM main
