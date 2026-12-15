!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: UniformUnitRandomValue gives uniform directions for small seeds

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RandomUtility, ONLY: UniformUnitRandomValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 1000
REAL(DFP) :: w(3), meanSq(3)
INTEGER(I4B) :: ii

! For uniform directions in 3D, the mean of each squared component is 1/3
meanSq = 0.0_DFP
DO ii = 1, n
  w = UniformUnitRandomValue(3_I4B, seed=ii)
  meanSq = meanSq + w**2 / n
END DO

CALL OK(ALL(ABS(meanSq - 1.0_DFP / 3.0_DFP) .LT. 0.08_DFP), &
        "no component dominates")

END PROGRAM main
