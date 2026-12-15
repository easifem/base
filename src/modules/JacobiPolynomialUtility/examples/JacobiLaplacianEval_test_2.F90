!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiLaplacianEval for degrees 1 and 2

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiLaplacianEval
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: scalar x
BLOCK
  REAL(DFP) :: ans
  ans = JacobiLaplacianEval(n=1_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                            x=0.3_DFP)
  CALL OK(ABS(ans) .LT. tol, "Scalar x, n=1, alpha=1, beta=0")
  ans = JacobiLaplacianEval(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                            x=0.3_DFP)
  CALL OK(ABS(ans - 5.0_DFP) .LT. tol, "Scalar x, n=2, alpha=1, beta=0")
END BLOCK

! Test 2: vector x
BLOCK
  REAL(DFP) :: ans(3)
  ans = JacobiLaplacianEval(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans - 5.0_DFP)) .LT. tol, &
          "Vector x, n=2, alpha=1, beta=0")
  ans = JacobiLaplacianEval(n=2_I4B, alpha=0.0_DFP, beta=0.0_DFP, x=x)
  CALL OK(MAXVAL(ABS(ans - 3.0_DFP)) .LT. tol, &
          "Vector x, n=2, alpha=beta=0")
END BLOCK

END PROGRAM main
