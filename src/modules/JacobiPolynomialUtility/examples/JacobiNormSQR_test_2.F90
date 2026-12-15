!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiNormSQR for alpha /= beta, high degree and
!          alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiNormSQR
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: ans

! Test 1: alpha = 1, beta = 0
ans = JacobiNormSQR(n=0_I4B, alpha=1.0_DFP, beta=0.0_DFP)
CALL OK(ABS(ans - 2.0_DFP) .LT. tol, "n=0, alpha=1, beta=0")
ans = JacobiNormSQR(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP)
CALL OK(ABS(ans - 2.0_DFP / 3.0_DFP) .LT. tol, "n=2, alpha=1, beta=0")

! Test 2: degrees 12, 13 and 20 of the Legendre case
ans = JacobiNormSQR(n=12_I4B, alpha=0.0_DFP, beta=0.0_DFP)
CALL OK(ABS(ans - 2.0_DFP / 25.0_DFP) .LT. tol, "n=12, alpha=beta=0")
ans = JacobiNormSQR(n=13_I4B, alpha=0.0_DFP, beta=0.0_DFP)
CALL OK(ABS(ans - 2.0_DFP / 27.0_DFP) .LT. tol, "n=13, alpha=beta=0")
ans = JacobiNormSQR(n=20_I4B, alpha=0.0_DFP, beta=0.0_DFP)
CALL OK(ABS(ans - 2.0_DFP / 41.0_DFP) .LT. tol, "n=20, alpha=beta=0")

! Test 3: n = 0 with alpha = beta = -0.5 is the weight integral
ans = JacobiNormSQR(n=0_I4B, alpha=-0.5_DFP, beta=-0.5_DFP)
CALL OK(ABS(ans - ACOS(-1.0_DFP)) .LT. tol, "n=0, alpha=beta=-0.5")

END PROGRAM main
