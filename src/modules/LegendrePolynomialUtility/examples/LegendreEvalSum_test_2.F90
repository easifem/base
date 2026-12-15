!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing LegendreEvalSum at one point

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreEval
USE LegendrePolynomialUtility, ONLY: LegendreEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: one point, all coefficients are nonzero
BLOCK
  REAL(DFP) :: x, ans, expected, coeff(0:3)

  x = 0.3_DFP
  coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP]
  ans = LegendreEvalSum(n=3_I4B, x=x, coeff=coeff)

  expected = 1.0_DFP + 2.0_DFP * x &
             + 1.5_DFP * (3.0_DFP * x**2 - 1.0_DFP) &
             + 2.0_DFP * (5.0_DFP * x**3 - 3.0_DFP * x)

  CALL OK(ABS(ans - expected) .LT. tol, "sum of P0 to P3 at x=0.3")
END BLOCK

! Test 2: one point, the sum at x=1 is the sum of coefficients
BLOCK
  REAL(DFP) :: ans, coeff(0:3)

  coeff = [1.0_DFP, -2.0_DFP, 3.0_DFP, 4.0_DFP]
  ans = LegendreEvalSum(n=3_I4B, x=1.0_DFP, coeff=coeff)
  CALL OK(ABS(ans - SUM(coeff)) .LT. tol, "sum at x=1")
END BLOCK

! Test 3: n=0 returns the constant
BLOCK
  REAL(DFP) :: ans, coeff(0:0)

  coeff = 5.0_DFP
  ans = LegendreEvalSum(n=0_I4B, x=0.3_DFP, coeff=coeff)
  CALL OK(ABS(ans - 5.0_DFP) .LT. tol, "n=0 returns coeff(0)")
END BLOCK

! Test 4: many points, compare with direct summation
BLOCK
  REAL(DFP) :: x(3), ans(3), expected(3), coeff(0:4)
  INTEGER(I4B) :: ii

  x = [-0.7_DFP, 0.1_DFP, 0.9_DFP]
  coeff = [1.0_DFP, -2.0_DFP, 0.5_DFP, 4.0_DFP, 3.0_DFP]
  ans = LegendreEvalSum(n=4_I4B, x=x, coeff=coeff)

  expected = 0.0_DFP
  DO ii = 0, 4
    expected = expected + coeff(ii) * LegendreEval(n=ii, x=x)
  END DO
  CALL OK(ALL(ABS(ans - expected) .LT. tol), "equals direct summation")
END BLOCK

END PROGRAM main
