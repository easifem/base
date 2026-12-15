!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Clenshaw and ChebClenshaw with an empty series give 0

PROGRAM main
USE GlobalData, ONLY: DFP
USE OrthogonalPolynomialUtility, ONLY: ChebClenshaw
USE OrthogonalPolynomialUtility, ONLY: Clenshaw
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP) :: c(0), alpha(0), beta(0)
REAL(DFP) :: x(3)

x = [-0.5_DFP, 0.0_DFP, 0.5_DFP]

! Test 1: recurrence series at one point
BLOCK
  REAL(DFP) :: s

  s = Clenshaw(x=0.5_DFP, alpha=alpha, beta=beta, c=c)
  CALL OK(s .EQ. 0.0_DFP, "Clenshaw_1: empty series is 0")
END BLOCK

! Test 2: recurrence series at several points
BLOCK
  REAL(DFP) :: s(3)

  s = Clenshaw(x=x, alpha=alpha, beta=beta, c=c)
  CALL OK(ALL(s .EQ. 0.0_DFP), "Clenshaw_2: empty series is 0")
END BLOCK

! Test 3: Chebyshev series at one point
BLOCK
  REAL(DFP) :: s

  s = Clenshaw(x=0.5_DFP, c=c)
  CALL OK(s .EQ. 0.0_DFP, "ChebClenshaw_1: empty series is 0")
END BLOCK

! Test 4: Chebyshev series at several points
BLOCK
  REAL(DFP) :: s(3)

  s = ChebClenshaw(x=x, c=c)
  CALL OK(ALL(s .EQ. 0.0_DFP), "ChebClenshaw_2: empty series is 0")
END BLOCK

END PROGRAM main
