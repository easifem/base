!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Testing LegendreJacobiRadauMatrix for n = 0 (one point rule)

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LegendrePolynomialUtility, ONLY: LegendreJacobiRadauMatrix
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: n = 0 and a = -1, the only point is -1
BLOCK
  REAL(DFP) :: d(1), e(1)
  CALL LegendreJacobiRadauMatrix(a=-1.0_DFP, n=0_I4B, D=d, E=e)
  CALL OK(ABS(d(1) + 1.0_DFP) .LT. tol, "n=0, a=-1, D(1) = -1")
END BLOCK

! Test 2: n = 0 and a = 1, the only point is 1
BLOCK
  REAL(DFP) :: d(1), e(1)
  CALL LegendreJacobiRadauMatrix(a=1.0_DFP, n=0_I4B, D=d, E=e)
  CALL OK(ABS(d(1) - 1.0_DFP) .LT. tol, "n=0, a=1, D(1) = 1")
END BLOCK

END PROGRAM main
