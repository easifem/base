!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: ChebClenshaw accepts a scalar x, like Clenshaw
!
! With c = [2, 0, 1] the series is c(0)/2 + T_2(x) = 2 x**2.

PROGRAM main
USE GlobalData, ONLY: DFP
USE OrthogonalPolynomialUtility, ONLY: ChebClenshaw
USE OrthogonalPolynomialUtility, ONLY: Clenshaw
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: scalar x gives 2 x**2 and the same value as Clenshaw
BLOCK
  REAL(DFP) :: c(0:2), x, y1, y2

  c = [2.0_DFP, 0.0_DFP, 1.0_DFP]
  x = 0.5_DFP

  y1 = ChebClenshaw(x=x, c=c)
  y2 = Clenshaw(x=x, c=c)

  CALL OK(ABS(y1 - 2.0_DFP * x * x) .LT. tol, "scalar x: value")
  CALL OK(ABS(y1 - y2) .LT. tol, "scalar x: same as Clenshaw")
END BLOCK

END PROGRAM main
