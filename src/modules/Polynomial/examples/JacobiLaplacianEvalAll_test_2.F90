!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiLaplacianEvalAll up to degree 2

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiLaplacianEvalAll
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: scalar x
BLOCK
  REAL(DFP) :: ans(3)
  ans = JacobiLaplacianEvalAll(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                               x=0.3_DFP)
  CALL OK(MAXVAL(ABS(ans - [0.0_DFP, 0.0_DFP, 5.0_DFP])) .LT. tol, &
          "Scalar x, n=2, alpha=1, beta=0")
END BLOCK

! Test 2: vector x
BLOCK
  REAL(DFP) :: ans(3, 3), x(3)
  x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]
  ans = JacobiLaplacianEvalAll(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                               x=x)
  CALL OK(MAXVAL(ABS(ans(:, 1:2))) .LT. tol, &
          "Vector x, columns of degree 0 and 1")
  CALL OK(MAXVAL(ABS(ans(:, 3) - 5.0_DFP)) .LT. tol, &
          "Vector x, column of degree 2")
END BLOCK

END PROGRAM main
