!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: NormalRandomValue gives no extreme first pair for small seeds

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RandomUtility, ONLY: NormalRandomValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 1000
REAL(DFP) :: x(2), radius(n)
INTEGER(I4B) :: ii

DO ii = 1, n
  x = NormalRandomValue(2_I4B, seed=ii)
  radius(ii) = NORM2(x)
END DO

! Test 1: the radius of the pair is above 3.1 for about 0.8% of the seeds
BLOCK
  CALL OK(COUNT(radius .GT. 3.1_DFP) .LT. 30, "few outliers")
END BLOCK

! Test 2: half of the radii are below SQRT(2 LOG(2))
BLOCK
  INTEGER(I4B) :: m
  m = COUNT(radius .LT. SQRT(2.0_DFP * LOG(2.0_DFP)))
  CALL OK(ABS(m - n / 2) .LT. 50, "median radius")
END BLOCK

! Test 3: the default seed is not an outlier
BLOCK
  x = NormalRandomValue(2_I4B)
  CALL OK(NORM2(x) .LT. 3.1_DFP, "default seed")
END BLOCK

END PROGRAM main
