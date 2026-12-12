!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: UniformRandomValueScalar with a seed

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT64
USE RandomUtility, ONLY: UniformRandomValue
USE RandomUtility, ONLY: UniformRandomValueScalar
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(INT64), PARAMETER :: p = 2147483647_INT64
REAL(DFP) :: u, v(1)
INTEGER(INT64) :: state
INTEGER(I4B) :: ii

! default seed is 1; the first 10 states of the generator are dropped,
! and state 11 is 823564440
u = UniformRandomValueScalar()
CALL OK(ABS(u - 823564440.0_DFP / REAL(p, DFP)) .LT. tol, "default seed")

! a given seed: run 11 steps of the generator
state = 12345_INT64
DO ii = 1, 11
  state = MOD(16807_INT64 * state, p)
END DO
u = UniformRandomValueScalar(seed=12345_I4B)
CALL OK(ABS(u - REAL(state, DFP) / REAL(p, DFP)) .LT. tol, "seed 12345")
CALL OK(u .GT. 0.0_DFP .AND. u .LT. 1.0_DFP, "value is in (0, 1)")

! same as the first entry of UniformRandomValue
v = UniformRandomValue(1_I4B, seed=12345_I4B)
CALL OK(u .EQ. v(1), "same as UniformRandomValue(1, seed)")

! the seed is not updated, so the same seed gives the same value
CALL OK(UniformRandomValueScalar(5_I4B) .EQ. &
        UniformRandomValueScalar(5_I4B), "seed is not updated")

! seed = 0 is replaced by seed = 1
CALL OK(UniformRandomValueScalar(0_I4B) .EQ. &
        UniformRandomValueScalar(1_I4B), "seed 0 is the same as seed 1")

END PROGRAM main
