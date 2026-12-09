!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiGradientCoeff for alpha + beta = -1 and n = 3

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEvalAll
USE JacobiPolynomialUtility, ONLY: JacobiGradientCoeff
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = -0.5_DFP
REAL(DFP), PARAMETER :: beta = -0.5_DFP

! Test 1: derivative of P_3 is 5 P_2 + 0.9375 P_0
BLOCK
  REAL(DFP) :: ans(0:n), expected(0:n)
  ans = JacobiGradientCoeff(n=n, alpha=alpha, beta=beta, &
                            coeff=[0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP])
  expected = [0.9375_DFP, 0.0_DFP, 5.0_DFP, 0.0_DFP]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "n=3, alpha=beta=-0.5, coefficients of dP_3/dx")
END BLOCK

! Test 2: the new coefficients give the derivative at a point
BLOCK
  REAL(DFP), PARAMETER :: x0 = 0.3_DFP
  REAL(DFP) :: coeff(0:n), ans(0:n), y1, y2
  coeff = [1.0_DFP, -2.0_DFP, 3.0_DFP, 0.5_DFP]
  ans = JacobiGradientCoeff(n=n, alpha=alpha, beta=beta, coeff=coeff)
  y1 = DOT_PRODUCT(ans, JacobiEvalAll(n=n, alpha=alpha, beta=beta, x=x0))
  y2 = DOT_PRODUCT(coeff, &
                   JacobiGradientEvalAll(n=n, alpha=alpha, beta=beta, x=x0))
  CALL OK(ABS(y1 - y2) .LT. tol, &
          "n=3, alpha=beta=-0.5, agrees with JacobiGradientEvalAll")
END BLOCK

END PROGRAM main
