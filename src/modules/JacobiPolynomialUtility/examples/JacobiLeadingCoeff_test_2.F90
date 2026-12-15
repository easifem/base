!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing JacobiLeadingCoeff for alpha /= beta, high degree and
!          alpha + beta = -1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE JacobiPolynomialUtility, ONLY: JacobiLeadingCoeff
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: ans

! Test 1: alpha = 1, beta = 0
ans = JacobiLeadingCoeff(n=1_I4B, alpha=1.0_DFP, beta=0.0_DFP)
CALL OK(ABS(ans - 1.5_DFP) .LT. tol, "n=1, alpha=1, beta=0")
ans = JacobiLeadingCoeff(n=2_I4B, alpha=1.0_DFP, beta=0.0_DFP)
CALL OK(ABS(ans - 2.5_DFP) .LT. tol, "n=2, alpha=1, beta=0")

! Test 2: alpha = beta = -0.5
ans = JacobiLeadingCoeff(n=2_I4B, alpha=-0.5_DFP, beta=-0.5_DFP)
CALL OK(ABS(ans - 0.75_DFP) .LT. tol, "n=2, alpha=beta=-0.5")
ans = JacobiLeadingCoeff(n=0_I4B, alpha=-0.5_DFP, beta=-0.5_DFP)
CALL OK(ABS(ans - 1.0_DFP) .LT. tol, "n=0, alpha=beta=-0.5")

! Test 3: a high degree gives a finite value
ans = JacobiLeadingCoeff(n=100_I4B, alpha=0.0_DFP, beta=0.0_DFP)
CALL OK(ans .LT. 1.0E+30_DFP, "n=100, alpha=beta=0 is finite")

END PROGRAM main
