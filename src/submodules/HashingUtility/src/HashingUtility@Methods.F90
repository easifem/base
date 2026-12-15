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

SUBMODULE(HashingUtility) Methods
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                StringToUID
!----------------------------------------------------------------------------

! Polynomial rolling hash, see
! https://cp-algorithms.com/string/string-hashing.html

MODULE PROCEDURE StringToUID_PolyRoll
! The weights are 1 to 256, and p is a prime larger than all of them, so
! short strings do not collide. All products stay below 257 * m, which
! fits in I4B.
INTEGER(I4B), PARAMETER :: p = 257_I4B
INTEGER(I4B), PARAMETER :: m = 1000009_I4B
INTEGER(I4B) :: p_pow, ii

p_pow = 1
ans = 0

DO ii = 1, LEN_TRIM(charVar)
  ans = MOD((ans + (ICHAR(charVar(ii:ii)) + 1) * p_pow), m)
  p_pow = MOD((p_pow * p), m)
END DO
END PROCEDURE StringToUID_PolyRoll

END SUBMODULE Methods
