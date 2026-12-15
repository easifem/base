! This program is a part of EASIFEM library
! Copyright (C) 2020-2021  Vikas Sharma, Ph.D
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(RandomUtility) Methods
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: stderr
USE InputUtility, ONLY: Input
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

! number of generator steps before the first output, see StartState
INTEGER(I4B), PARAMETER :: WARM_UP = 10

CONTAINS

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RandomValue1
REAL(DFP), PARAMETER :: twopi = 2.0_DFP * 3.141592653589793_DFP
REAL(DFP) :: val, y, u(2)
INTEGER(I4B) :: i

IF (PRESENT(distribution)) THEN
  SELECT CASE (UpperCase(TRIM(distribution)))
  CASE ("UNIFORM")
    CALL RANDOM_NUMBER(ans)

  CASE ("NORMAL")
    ! Box-Muller; 1 - u(1) is in (0, 1], so LOG is finite
    CALL RANDOM_NUMBER(u)
    ans = SQRT(-2.0_DFP * LOG(1.0_DFP - u(1))) * COS(twopi * u(2))

  CASE ("BINOMIAL")
    ! old name, not a binomial distribution; kept for old callers
    val = 0.0_DFP
    DO i = 1, 20
      CALL RANDOM_NUMBER(y)
      val = val + y
    END DO
    ans = val - 10.0_DFP

  CASE DEFAULT
    CALL ErrorMsg( &
      msg="unknown distribution: "//TRIM(distribution)// &
      "; a uniform number is returned", &
      file=__FILE__, &
      routine="obj_RandomValue1()", &
      line=__LINE__, &
      unitno=stderr)
    CALL RANDOM_NUMBER(ans)
  END SELECT
ELSE
  CALL RANDOM_NUMBER(ans)
END IF

END PROCEDURE obj_RandomValue1

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RandomValue2
REAL(DFP) :: a, diff, val(2)

val(1) = from
val(2) = to

diff = ABS(val(1) - val(2))
CALL RANDOM_NUMBER(a)
Ans = a * diff + MINVAL(val)
END PROCEDURE obj_RandomValue2

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RandomValue3
REAL(DFP) :: a
INTEGER(INT64) :: lo, hi, offset

lo = INT(MIN(from, to), INT64)
hi = INT(MAX(from, to), INT64)

! each of the hi - lo + 1 integers gets an interval of the same
! length in [0, 1); the offset from lo is computed in INTEGER(INT64),
! because it can be larger than HUGE(1_I4B)
CALL RANDOM_NUMBER(a)
offset = FLOOR(a * (REAL(hi, DFP) - REAL(lo, DFP) + 1.0_DFP), KIND=INT64)
! rounding can make the offset too large by one
offset = MIN(offset, hi - lo)
ans = INT(lo + offset, I4B)
END PROCEDURE obj_RandomValue3

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RandomValue4
INTEGER(I4B) :: posi, from, to
! an empty val has no entry to select
IF (SIZE(val) .EQ. 0) THEN
  ans = 0
  RETURN
END IF

from = 1
to = SIZE(val)
posi = RandomValue(from=from, to=to)
ans = val(posi)
END PROCEDURE obj_RandomValue4

!----------------------------------------------------------------------------
!                                                                RandomValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RandomValue5
INTEGER(I4B) :: i1, i2, from, to

! an empty val has no entry to select
IF (SIZE(val) .EQ. 0) THEN
  ans = 0
  RETURN
END IF

from = 1
to = SIZE(val, 1)
i1 = RandomValue(from=from, to=to)

to = SIZE(val, 2)
i2 = RandomValue(from=from, to=to)

ans = Val(i1, i2)
END PROCEDURE obj_RandomValue5

!----------------------------------------------------------------------------
!                                                                 RandomValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RandomValue6
INTEGER(I4B) :: posi, from, to

! an empty val has no entry to select
IF (SIZE(val) .EQ. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF

from = 1
to = SIZE(val)
posi = RandomValue(from=from, to=to)
ans = val(posi)
END PROCEDURE obj_RandomValue6

!----------------------------------------------------------------------------
!                                                                 RandomValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RandomValue7
INTEGER(I4B) :: i1, i2, from, to

! an empty val has no entry to select
IF (SIZE(val) .EQ. 0) THEN
  ans = 0.0_DFP
  RETURN
END IF

from = 1
to = SIZE(val, 1)
i1 = RandomValue(from=from, to=to)

to = SIZE(val, 2)
i2 = RandomValue(from=from, to=to)

ans = val(i1, i2)
END PROCEDURE obj_RandomValue7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE UniformRandomValue1
INTEGER(I4B) :: i, seed0

seed0 = StartState(seed)

DO i = 1, n
  seed0 = NextState(seed0)
  ans(i) = StateToUnit(seed0)
END DO
END PROCEDURE UniformRandomValue1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE UniformRandomValue2
INTEGER(I4B) :: i, seed0

seed0 = StartState(seed)

DO i = 1, n
  seed0 = NextState(seed0)
  ans(i) = a + (b - a) * StateToUnit(seed0)
END DO
END PROCEDURE UniformRandomValue2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE UniformUnitRandomValue1
REAL(DFP) :: norm

!  Get M values from a standard normal distribution.
w = NormalRandomValue(m, seed)

!  Compute the length of the vector.
norm = SQRT(SUM(w(1:m)**2))

!  Normalize the vector.
w(1:m) = w(1:m) / norm

END PROCEDURE UniformUnitRandomValue1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE UniformRandomValueScalar1
INTEGER(I4B) :: seed0

seed0 = NextState(StartState(seed))
ans = StateToUnit(seed0)
END PROCEDURE UniformRandomValueScalar1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE NormalRandomValue1
INTEGER(I4B) :: k, m
REAL(DFP) :: r(n + 1)
REAL(DFP), PARAMETER :: twopi = 2.0_DFP * 3.141592653589793_DFP

IF (n .LE. 0) RETURN

! Box-Muller: each pair of uniform values gives two normal values.
! For odd n one more pair is drawn, and its second value is not used.
m = (n + 1) / 2
r(1:2 * m) = UniformRandomValue(2 * m, seed)

DO k = 1, n / 2
  x(2 * k - 1) = SQRT(-2.0_DFP * LOG(r(2 * k - 1))) * COS(twopi * r(2 * k))
  x(2 * k) = SQRT(-2.0_DFP * LOG(r(2 * k - 1))) * SIN(twopi * r(2 * k))
END DO

IF (MOD(n, 2) .EQ. 1) THEN
  x(n) = SQRT(-2.0_DFP * LOG(r(2 * m - 1))) * COS(twopi * r(2 * m))
END IF
END PROCEDURE NormalRandomValue1

!----------------------------------------------------------------------------
!                                                                 NextState
!----------------------------------------------------------------------------

! One step of the Park-Miller generator: MOD(16807 * state, 2147483647),
! computed without overflow of INTEGER(I4B).

PURE FUNCTION NextState(state) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: state
  INTEGER(I4B) :: ans, k
  k = state / 127773
  ans = 16807 * (state - k * 127773) - k * 2836
  IF (ans .LT. 0) ans = ans + 2147483647
END FUNCTION NextState

!----------------------------------------------------------------------------
!                                                               StateToUnit
!----------------------------------------------------------------------------

! Maps a state in 1..2147483646 to state / (2**31 - 1), a value in
! (0, 1). The division is done in REAL64. In REAL32 the largest states
! round to 1, so the value is kept below 1.

PURE FUNCTION StateToUnit(state) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: state
  REAL(DFP) :: ans
  REAL(REAL64), PARAMETER :: modulus = 2147483647.0_REAL64
  ans = REAL(REAL(state, REAL64) / modulus, DFP)
  ans = MIN(ans, NEAREST(1.0_DFP, -1.0_DFP))
END FUNCTION StateToUnit

!----------------------------------------------------------------------------
!                                                                StartState
!----------------------------------------------------------------------------

! State of the generator before the first output. The generator runs
! WARM_UP steps from the seed, because the first steps from a small seed
! give values close to zero.

PURE FUNCTION StartState(seed) RESULT(ans)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: seed
  INTEGER(I4B) :: ans, i
  ans = ValidSeed(seed)
  DO i = 1, WARM_UP
    ans = NextState(ans)
  END DO
END FUNCTION StartState

!----------------------------------------------------------------------------
!                                                                 ValidSeed
!----------------------------------------------------------------------------

! Maps seed (default 1) into 1..2147483646, the valid range of the
! Park-Miller generator, so that seed = 0 or a negative seed cannot
! give zero (and LOG(0) in NormalRandomValue).

PURE FUNCTION ValidSeed(seed) RESULT(ans)
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: seed
  INTEGER(I4B) :: ans
  ans = MODULO(INPUT(option=seed, default=1_I4B), 2147483647_I4B)
  IF (ans .EQ. 0) ans = 1
END FUNCTION ValidSeed

END SUBMODULE Methods
