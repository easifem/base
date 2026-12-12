!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: UniformRandomValueScalar divides the state by 2**31 - 1

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT64
USE RandomUtility, ONLY: UniformRandomValue
USE RandomUtility, ONLY: UniformRandomValueScalar
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(INT64), PARAMETER :: p = 2147483647_INT64
REAL(DFP), PARAMETER :: tol = 4.0_DFP * EPSILON(1.0_DFP)
REAL(DFP) :: u, expect, v(3)
INTEGER(INT64) :: state
INTEGER(I4B) :: ii

! Test 1: the old factor 4.656612875E-10 gave a relative error of
! about 5E-11; now the value is state / p up to rounding
BLOCK
  state = 12345_INT64
  DO ii = 1, 11
    state = MOD(16807_INT64 * state, p)
  END DO
  expect = REAL(state, DFP) / REAL(p, DFP)
  u = UniformRandomValueScalar(seed=12345_I4B)
  CALL OK(ABS(u - expect) .LE. tol * expect, "seed 12345: exact")
END BLOCK

! Test 2: the same for the vector version, three values
BLOCK
  state = 7_INT64
  DO ii = 1, 10
    state = MOD(16807_INT64 * state, p)
  END DO
  v = UniformRandomValue(3_I4B, seed=7_I4B)
  DO ii = 1, 3
    state = MOD(16807_INT64 * state, p)
    expect = REAL(state, DFP) / REAL(p, DFP)
    CALL OK(ABS(v(ii) - expect) .LE. tol * expect, "vector: exact")
  END DO
END BLOCK

END PROGRAM main
