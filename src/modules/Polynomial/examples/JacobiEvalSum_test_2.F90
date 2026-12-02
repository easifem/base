!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiEvalSum at one point and for alpha /= beta

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiEval
USE JacobiPolynomialUtility, ONLY: JacobiEvalSum
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = 1.0_DFP, beta = 0.5_DFP
REAL(DFP) :: coeff(0:n)

coeff = [1.0_DFP, -2.0_DFP, 3.0_DFP, 0.5_DFP, -0.25_DFP]

! Test 1: scalar x agrees with the direct sum
BLOCK
  REAL(DFP) :: ans, expected
  INTEGER(I4B) :: ii
  ans = JacobiEvalSum(n=n, alpha=alpha, beta=beta, x=0.3_DFP, &
                      coeff=coeff)
  expected = 0.0_DFP
  DO ii = 0, n
    expected = expected + coeff(ii) * JacobiEval(n=ii, alpha=alpha, &
                                                 beta=beta, x=0.3_DFP)
  END DO
  CALL OK(ABS(ans - expected) .LT. tol, "Scalar x, alpha=1, beta=0.5")
END BLOCK

! Test 2: vector x agrees with the direct sum
BLOCK
  REAL(DFP) :: ans(3), expected(3), x(3)
  INTEGER(I4B) :: ii
  x = [-0.9_DFP, 0.1_DFP, 1.0_DFP]
  ans = JacobiEvalSum(n=n, alpha=alpha, beta=beta, x=x, coeff=coeff)
  expected = 0.0_DFP
  DO ii = 0, n
    expected = expected + coeff(ii) * JacobiEval(n=ii, alpha=alpha, &
                                                 beta=beta, x=x)
  END DO
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "Vector x, alpha=1, beta=0.5")
END BLOCK

! Test 3: n = 0 returns the only coefficient
BLOCK
  REAL(DFP) :: ans
  ans = JacobiEvalSum(n=0_I4B, alpha=alpha, beta=beta, x=0.3_DFP, &
                      coeff=[2.5_DFP])
  CALL OK(ABS(ans - 2.5_DFP) .LT. tol, "Scalar x, n=0")
END BLOCK

END PROGRAM main
