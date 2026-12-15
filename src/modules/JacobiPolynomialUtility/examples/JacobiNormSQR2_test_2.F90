!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiNormSQR2 for alpha /= beta, high degree and
!          alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiNormSQR2
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP

! Test 1: alpha = 1, beta = 0
BLOCK
  REAL(DFP) :: ans(0:2)
  ans = JacobiNormSQR2(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP)
  CALL OK(MAXVAL(ABS(ans - [2.0_DFP, 1.0_DFP, 2.0_DFP / 3.0_DFP])) &
          .LT. tol, "n=2, alpha=1, beta=0")
END BLOCK

! Test 2: the Legendre case up to degree 20
BLOCK
  REAL(DFP) :: ans(0:20), expected(0:20)
  INTEGER(I4B) :: ii
  ans = JacobiNormSQR2(n=20_I4B, alpha=0.0_DFP, beta=0.0_DFP)
  expected = [(2.0_DFP / (2.0_DFP * ii + 1.0_DFP), ii=0, 20)]
  CALL OK(MAXVAL(ABS(ans - expected)) .LT. tol, "n=20, alpha=beta=0")
END BLOCK

! Test 3: alpha = beta = -0.5
BLOCK
  REAL(DFP) :: ans(0:1), pi
  pi = ACOS(-1.0_DFP)
  ans = JacobiNormSQR2(n=1_I4B, alpha=-0.5_DFP, beta=-0.5_DFP)
  CALL OK(MAXVAL(ABS(ans - [pi, 0.125_DFP * pi])) .LT. tol, &
          "n=1, alpha=beta=-0.5")
END BLOCK

END PROGRAM main
