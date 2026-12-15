!> author: Vikas Sharma, Ph. D.
! date: 2026-12-09
! summary: Chebyshev1 evaluation functions return zero for negative n

PROGRAM main
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1EvalSum
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientEval
USE Chebyshev1PolynomialUtility, ONLY: Chebyshev1GradientEvalSum
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = -1
REAL(DFP) :: x(3), y, v(3), c(0:-1)

x = [-0.5_DFP, 0.3_DFP, 0.9_DFP]

! Test 1: Chebyshev1GradientEval, one point and many points
y = 99.0_DFP
y = Chebyshev1GradientEval(n=n, x=0.3_DFP)
CALL OK(y .EQ. 0.0_DFP, "GradientEval, scalar, n=-1")
v = 99.0_DFP
v = Chebyshev1GradientEval(n=n, x=x)
CALL OK(ALL(v .EQ. 0.0_DFP), "GradientEval, vector, n=-1")

! Test 2: Chebyshev1EvalSum, one point and many points
y = 99.0_DFP
y = Chebyshev1EvalSum(n=n, x=0.3_DFP, coeff=c)
CALL OK(y .EQ. 0.0_DFP, "EvalSum, scalar, n=-1")
v = 99.0_DFP
v = Chebyshev1EvalSum(n=n, x=x, coeff=c)
CALL OK(ALL(v .EQ. 0.0_DFP), "EvalSum, vector, n=-1")

! Test 3: Chebyshev1GradientEvalSum, first and kth derivative
y = 99.0_DFP
y = Chebyshev1GradientEvalSum(n=n, x=0.3_DFP, coeff=c)
CALL OK(y .EQ. 0.0_DFP, "GradientEvalSum, scalar, n=-1")
v = 99.0_DFP
v = Chebyshev1GradientEvalSum(n=n, x=x, coeff=c)
CALL OK(ALL(v .EQ. 0.0_DFP), "GradientEvalSum, vector, n=-1")
y = 99.0_DFP
y = Chebyshev1GradientEvalSum(n=n, x=0.3_DFP, coeff=c, k=1_I4B)
CALL OK(y .EQ. 0.0_DFP, "GradientEvalSum, k=1, scalar, n=-1")
v = 99.0_DFP
v = Chebyshev1GradientEvalSum(n=n, x=x, coeff=c, k=1_I4B)
CALL OK(ALL(v .EQ. 0.0_DFP), "GradientEvalSum, k=1, vector, n=-1")
END PROGRAM main
