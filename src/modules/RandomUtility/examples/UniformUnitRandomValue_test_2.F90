!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: UniformUnitRandomValue for m = 0 and m = 1 and default seed

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RandomUtility, ONLY: UniformUnitRandomValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! Test 1: m = 0 gives an empty vector
BLOCK
  CALL OK(SIZE(UniformUnitRandomValue(0_I4B, seed=2_I4B)) .EQ. 0, "m = 0")
END BLOCK

! Test 2: m = 1 gives 1 or -1
BLOCK
  REAL(DFP) :: w(1)
  w = UniformUnitRandomValue(1_I4B, seed=12345_I4B)
  CALL OK(ABS(ABS(w(1)) - 1.0_DFP) .LT. tol, "m = 1 gives 1 or -1")
END BLOCK

! Test 3: the default seed is 1
BLOCK
  REAL(DFP) :: w(3), z(3)
  w = UniformUnitRandomValue(3_I4B)
  z = UniformUnitRandomValue(3_I4B, seed=1_I4B)
  CALL OK(ALL(w .EQ. z), "default seed is 1")
END BLOCK

END PROGRAM main
