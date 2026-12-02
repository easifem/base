!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiInvTransform at one point and for alpha /= beta

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiInvTransform
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: coeff(0:2)

! These coefficients represent (1 + x)**2 when alpha = 1 and beta = 0
coeff = [2.0_DFP / 3.0_DFP, 16.0_DFP / 15.0_DFP, 0.4_DFP]

! Test 1: scalar x
BLOCK
  REAL(DFP) :: ans
  ans = JacobiInvTransform(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                           coeff=coeff, x=0.3_DFP)
  CALL OK(ABS(ans - 1.69_DFP) .LT. tol, "Scalar x, alpha=1, beta=0")
END BLOCK

! Test 2: vector x
BLOCK
  REAL(DFP) :: ans(3), x(3)
  x = [-1.0_DFP, 0.1_DFP, 1.0_DFP]
  ans = JacobiInvTransform(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP, &
                           coeff=coeff, x=x)
  CALL OK(MAXVAL(ABS(ans - (1.0_DFP + x)**2)) .LT. tol, &
          "Vector x, alpha=1, beta=0")
END BLOCK

END PROGRAM main
