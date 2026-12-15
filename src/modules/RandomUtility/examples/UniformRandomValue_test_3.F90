!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: UniformRandomValue edge cases of n, seed, a and b
!
! Description:
!   The generator works with seeds in 1..2147483646. Any other seed is
!   mapped into this range with MODULO(seed, 2147483647).

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RandomUtility, ONLY: UniformRandomValue
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: n = 0 gives an empty vector
BLOCK
  CALL OK(SIZE(UniformRandomValue(0_I4B, seed=3_I4B)) .EQ. 0, &
          "n = 0: unit interval")
  CALL OK(SIZE(UniformRandomValue(0_I4B, 1.0_DFP, 2.0_DFP)) .EQ. 0, &
          "n = 0: (a, b)")
END BLOCK

! Test 2: a negative seed is mapped with MODULO
BLOCK
  REAL(DFP) :: u(4), v(4)
  u = UniformRandomValue(4_I4B, seed=-5_I4B)
  v = UniformRandomValue(4_I4B, seed=2147483642_I4B)
  CALL OK(ALL(u .EQ. v), "seed -5 is the same as 2147483642")
END BLOCK

! Test 3: seed = 2147483647 is mapped to 0, which acts like 1
BLOCK
  REAL(DFP) :: u(4), v(4)
  u = UniformRandomValue(4_I4B, seed=2147483647_I4B)
  v = UniformRandomValue(4_I4B, seed=1_I4B)
  CALL OK(ALL(u .EQ. v), "seed 2147483647 is the same as 1")
END BLOCK

! Test 4: the first values do not depend on n
BLOCK
  REAL(DFP) :: u(3), v(7)
  u = UniformRandomValue(3_I4B, seed=9_I4B)
  v = UniformRandomValue(7_I4B, seed=9_I4B)
  CALL OK(ALL(u .EQ. v(1:3)), "first values do not depend on n")
END BLOCK

! Test 5: the default seed of the (a, b) version is 1
BLOCK
  REAL(DFP) :: u(3), v(3)
  u = UniformRandomValue(3_I4B, -1.0_DFP, 4.0_DFP)
  v = UniformRandomValue(3_I4B, -1.0_DFP, 4.0_DFP, seed=1_I4B)
  CALL OK(ALL(u .EQ. v), "(a, b): default seed is 1")
END BLOCK

! Test 6: a = b gives a
BLOCK
  REAL(DFP) :: u(3)
  u = UniformRandomValue(3_I4B, 2.5_DFP, 2.5_DFP, seed=4_I4B)
  CALL OK(ALL(u .EQ. 2.5_DFP), "a = b gives a")
END BLOCK

END PROGRAM main
