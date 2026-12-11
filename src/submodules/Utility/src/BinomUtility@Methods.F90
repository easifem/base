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

SUBMODULE(BinomUtility) Methods
IMPLICIT NONE
CONTAINS

! In all procedures the product comes before the division. The product is
! an integer that is a multiple of ii, so the quotient has no rounding
! error while the product is exactly representable.

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real32_Binom_Int8
INTEGER(INT64) :: ii

ans = 0.0_REAL32
IF (k .LT. 0_INT8) RETURN

ans = 1.0_REAL32
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL32) / REAL(ii, KIND=REAL32)
END DO
END PROCEDURE Real32_Binom_Int8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real32_Binom_Int16
INTEGER(INT64) :: ii

ans = 0.0_REAL32
IF (k .LT. 0_INT16) RETURN

ans = 1.0_REAL32
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL32) / REAL(ii, KIND=REAL32)
END DO
END PROCEDURE Real32_Binom_Int16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real32_Binom_Int32
INTEGER(INT64) :: ii

ans = 0.0_REAL32
IF (k .LT. 0_INT32) RETURN

ans = 1.0_REAL32
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL32) / REAL(ii, KIND=REAL32)
END DO
END PROCEDURE Real32_Binom_Int32

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real32_Binom_Int64
INTEGER(INT64) :: ii

ans = 0.0_REAL32
IF (k .LT. 0_INT64) RETURN

ans = 1.0_REAL32
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL32) / REAL(ii, KIND=REAL32)
END DO
END PROCEDURE Real32_Binom_Int64

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real64_Binom_Int8
INTEGER(INT64) :: ii

ans = 0.0_REAL64
IF (k .LT. 0_INT8) RETURN

ans = 1.0_REAL64
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL64) / REAL(ii, KIND=REAL64)
END DO
END PROCEDURE Real64_Binom_Int8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real64_Binom_Int16
INTEGER(INT64) :: ii

ans = 0.0_REAL64
IF (k .LT. 0_INT16) RETURN

ans = 1.0_REAL64
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL64) / REAL(ii, KIND=REAL64)
END DO
END PROCEDURE Real64_Binom_Int16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real64_Binom_Int32
INTEGER(INT64) :: ii

ans = 0.0_REAL64
IF (k .LT. 0_INT32) RETURN

ans = 1.0_REAL64
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL64) / REAL(ii, KIND=REAL64)
END DO
END PROCEDURE Real64_Binom_Int32

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Real64_Binom_Int64
INTEGER(INT64) :: ii

ans = 0.0_REAL64
IF (k .LT. 0_INT64) RETURN

ans = 1.0_REAL64
DO ii = 1_INT64, k
  ans = ans * REAL(n - ii + 1_INT64, KIND=REAL64) / REAL(ii, KIND=REAL64)
END DO
END PROCEDURE Real64_Binom_Int64

END SUBMODULE Methods
