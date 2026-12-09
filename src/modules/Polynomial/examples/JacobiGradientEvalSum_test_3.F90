!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiGradientEvalSum for k = 0 and k < 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiGradientEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: x0 = 0.3_DFP
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: k = 0 with alpha = beta = 0 (Legendre) is the sum itself
! 1 * P0 + 2 * P1 + 3 * P2 = 1 + 2 x + 1.5 (3 x^2 - 1)
BLOCK
  REAL(DFP) :: coeff(0:2), ans(3), ans0
  coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ans0 = JacobiGradientEvalSum(n=2_I4B, alpha=0.0_DFP, beta=0.0_DFP, &
                               x=x0, coeff=coeff, k=0_I4B)
  CALL OK(ABS(ans0 - (1.0_DFP + 2.0_DFP * x0 + &
                      1.5_DFP * (3.0_DFP * x0 * x0 - 1.0_DFP))) &
          .LT. tol, "Scalar x, k=0, alpha=beta=0")
  ans = JacobiGradientEvalSum(n=2_I4B, alpha=0.0_DFP, beta=0.0_DFP, &
                              x=x, coeff=coeff, k=0_I4B)
  CALL OK(MAXVAL(ABS(ans - (1.0_DFP + 2.0_DFP * x + &
                            1.5_DFP * (3.0_DFP * x * x - 1.0_DFP)))) &
          .LT. tol, "Vector x, k=0, alpha=beta=0")
END BLOCK

! Test 2: k = 0 with alpha = beta = -0.5 (alpha + beta = -1)
! P1 = x / 2, so 1 * P0 + 2 * P1 = 1 + x
BLOCK
  REAL(DFP) :: coeff(0:1), ans(3), ans0
  coeff = [1.0_DFP, 2.0_DFP]
  ans0 = JacobiGradientEvalSum(n=1_I4B, alpha=-0.5_DFP, beta=-0.5_DFP, &
                               x=x0, coeff=coeff, k=0_I4B)
  CALL OK(ABS(ans0 - (1.0_DFP + x0)) .LT. tol, &
          "Scalar x, k=0, alpha=beta=-0.5")
  ans = JacobiGradientEvalSum(n=1_I4B, alpha=-0.5_DFP, beta=-0.5_DFP, &
                              x=x, coeff=coeff, k=0_I4B)
  CALL OK(MAXVAL(ABS(ans - (1.0_DFP + x))) .LT. tol, &
          "Vector x, k=0, alpha=beta=-0.5")
END BLOCK

! Test 3: a negative k gives 0
BLOCK
  REAL(DFP) :: coeff(0:2), ans(3), ans0
  coeff = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  ans0 = JacobiGradientEvalSum(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                               x=x0, coeff=coeff, k=-1_I4B)
  CALL OK(ABS(ans0) .LT. tol, "Scalar x, k=-1")
  ans = JacobiGradientEvalSum(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                              x=x, coeff=coeff, k=-1_I4B)
  CALL OK(MAXVAL(ABS(ans)) .LT. tol, "Vector x, k=-1")
END BLOCK

END PROGRAM main
