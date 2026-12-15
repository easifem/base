!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing JacobiNormSQR for alpha + beta = -1 and high degrees

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiBeta
USE JacobiPolynomialUtility, ONLY: JacobiNormSQR
USE JacobiPolynomialUtility, ONLY: JacobiNormSQR2
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP), PARAMETER :: alpha = -0.25_DFP, beta = -0.75_DFP

! Test 1: n = 0 with alpha + beta = -1 is the integral of the weight
BLOCK
  REAL(DFP) :: ans, expected
  ans = JacobiNormSQR(n=0_I4B, alpha=alpha, beta=beta)
  expected = JacobiBeta(n=0_I4B, alpha=alpha, beta=beta)
  CALL OK(ABS(ans - expected) .LT. tol, "n=0, alpha+beta=-1")
END BLOCK

! Test 2: JacobiNormSQR agrees with JacobiNormSQR2 for alpha+beta = -1
BLOCK
  REAL(DFP) :: ans(0:10), expected(0:10)
  INTEGER(I4B) :: ii
  expected = JacobiNormSQR2(n=10_I4B, alpha=alpha, beta=beta)
  DO ii = 0, 10
    ans(ii) = JacobiNormSQR(n=ii, alpha=alpha, beta=beta)
  END DO
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, &
          "degrees 0 to 10, alpha+beta=-1, all finite")
END BLOCK

! Test 3: high degree, Legendre case, h_n = 2 / (2n + 1)
BLOCK
  REAL(DFP) :: ans
  ans = JacobiNormSQR(n=200_I4B, alpha=0.0_DFP, beta=0.0_DFP)
  CALL OK(ABS(ans - 2.0_DFP / 401.0_DFP) .LT. tol, &
          "n=200, alpha=beta=0")
END BLOCK

END PROGRAM main
