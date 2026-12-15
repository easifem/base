!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Legendre evaluation functions return zero for negative n

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreEvalSum
USE LegendrePolynomialUtility, ONLY: LegendreGradientEval
USE LegendrePolynomialUtility, ONLY: LegendreGradientEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = -1
REAL(DFP) :: x(3), y, v(3), c(0:-1)

x = [-0.5_DFP, 0.3_DFP, 0.9_DFP]

! Test 1: LegendreGradientEval, one point and many points
y = 99.0_DFP
y = LegendreGradientEval(n=n, x=0.3_DFP)
CALL OK(y .EQ. 0.0_DFP, "GradientEval, scalar, n=-1")
v = 99.0_DFP
v = LegendreGradientEval(n=n, x=x)
CALL OK(ALL(v .EQ. 0.0_DFP), "GradientEval, vector, n=-1")

! Test 2: LegendreEvalSum, one point and many points
y = 99.0_DFP
y = LegendreEvalSum(n=n, x=0.3_DFP, coeff=c)
CALL OK(y .EQ. 0.0_DFP, "EvalSum, scalar, n=-1")
v = 99.0_DFP
v = LegendreEvalSum(n=n, x=x, coeff=c)
CALL OK(ALL(v .EQ. 0.0_DFP), "EvalSum, vector, n=-1")

! Test 3: LegendreGradientEvalSum, first and kth derivative
y = 99.0_DFP
y = LegendreGradientEvalSum(n=n, x=0.3_DFP, coeff=c)
CALL OK(y .EQ. 0.0_DFP, "GradientEvalSum, scalar, n=-1")
v = 99.0_DFP
v = LegendreGradientEvalSum(n=n, x=x, coeff=c)
CALL OK(ALL(v .EQ. 0.0_DFP), "GradientEvalSum, vector, n=-1")
y = 99.0_DFP
y = LegendreGradientEvalSum(n=n, x=0.3_DFP, coeff=c, k=1_I4B)
CALL OK(y .EQ. 0.0_DFP, "GradientEvalSum, k=1, scalar, n=-1")
v = 99.0_DFP
v = LegendreGradientEvalSum(n=n, x=x, coeff=c, k=1_I4B)
CALL OK(ALL(v .EQ. 0.0_DFP), "GradientEvalSum, k=1, vector, n=-1")
END PROGRAM main
