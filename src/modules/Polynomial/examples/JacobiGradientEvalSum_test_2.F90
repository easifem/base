!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiGradientEvalSum at one point and for kth
!          derivatives

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 2
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = 1.0_DFP, beta = 0.0_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP
REAL(DFP) :: coeff(0:n), x(3)

! With alpha = 1 and beta = 0 the sum is
! 1 + 2 * (1.5 x + 0.5) + 3 * (2.5 x^2 + x - 0.5)
coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP]
x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: first derivative without k
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x0, &
                               coeff=coeff)
  CALL OK(ABS(ans0 - (15.0_DFP * x0 + 6.0_DFP)) .LT. tol, "Scalar x")
  ans = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x, &
                              coeff=coeff)
  CALL OK(MAXVAL(ABS(ans - (15.0_DFP * x + 6.0_DFP))) .LT. tol, &
          "Vector x")
END BLOCK

! Test 2: k = 1 is the same as the call without k
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x0, &
                               coeff=coeff, k=1_I4B)
  CALL OK(ABS(ans0 - (15.0_DFP * x0 + 6.0_DFP)) .LT. tol, &
          "Scalar x, k=1")
  ans = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x, &
                              coeff=coeff, k=1_I4B)
  CALL OK(MAXVAL(ABS(ans - (15.0_DFP * x + 6.0_DFP))) .LT. tol, &
          "Vector x, k=1")
END BLOCK

! Test 3: k = 2 is the second derivative
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x0, &
                               coeff=coeff, k=2_I4B)
  CALL OK(ABS(ans0 - 15.0_DFP) .LT. tol, "Scalar x, k=2")
  ans = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x, &
                              coeff=coeff, k=2_I4B)
  CALL OK(MAXVAL(ABS(ans - 15.0_DFP)) .LT. tol, "Vector x, k=2")
END BLOCK

! Test 4: the derivative is zero for k > n
BLOCK
  REAL(DFP) :: ans(3), ans0
  ans0 = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x0, &
                               coeff=coeff, k=3_I4B)
  CALL OK(ABS(ans0) .LT. tol, "Scalar x, k=3")
  ans = JacobiGradientEvalSum(n=n, alpha=alpha, beta=beta, x=x, &
                              coeff=coeff, k=3_I4B)
  CALL OK(MAXVAL(ABS(ans)) .LT. tol, "Vector x, k=3")
END BLOCK

! Test 5: k = 0 is the sum itself
BLOCK
  REAL(DFP) :: ans0
  ans0 = JacobiGradientEvalSum(n=n, alpha=0.0_DFP, beta=0.0_DFP, x=x0, &
                               coeff=coeff, k=0_I4B)
  CALL OK(ABS(ans0 - (1.0_DFP + 2.0_DFP * x0 + &
                      1.5_DFP * (3.0_DFP * x0 * x0 - 1.0_DFP))) &
          .LT. tol, "Scalar x, k=0, alpha=beta=0")
END BLOCK

END PROGRAM main
