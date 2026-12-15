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

SUBMODULE(ArangeUtility) Methods
USE InputUtility, ONLY: Input
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                    arange
!----------------------------------------------------------------------------

MODULE PROCEDURE arange_Int8
! Internal var
! INT64, because iend - istart and n can be too large for INT8
INTEGER(INT64) :: incr
INTEGER(INT64) :: i
INTEGER(INT64) :: n
incr = INT(INPUT(default=1_INT8, option=increment), INT64)
IF (incr .EQ. 0_INT64) ERROR STOP "ArangeUtility Arange: increment is zero"
! number of values of DO i = istart, iend, incr
n = (INT(iend, INT64) - INT(istart, INT64) + incr) / incr
n = MAX(n, 0_INT64)
ALLOCATE (Ans(n))
DO CONCURRENT(i=1:n)
  Ans(i) = INT(INT(istart, INT64) + (i - 1_INT64) * incr, INT8)
END DO
END PROCEDURE arange_Int8

!----------------------------------------------------------------------------
!                                                                    arange
!----------------------------------------------------------------------------

MODULE PROCEDURE arange_Int16
! Internal var
! INT64, because iend - istart and n can be too large for INT16
INTEGER(INT64) :: incr
INTEGER(INT64) :: i
INTEGER(INT64) :: n
incr = INT(INPUT(default=1_INT16, option=increment), INT64)
IF (incr .EQ. 0_INT64) ERROR STOP "ArangeUtility Arange: increment is zero"
! number of values of DO i = istart, iend, incr
n = (INT(iend, INT64) - INT(istart, INT64) + incr) / incr
n = MAX(n, 0_INT64)
ALLOCATE (Ans(n))
DO CONCURRENT(i=1:n)
  Ans(i) = INT(INT(istart, INT64) + (i - 1_INT64) * incr, INT16)
END DO
END PROCEDURE arange_Int16

!----------------------------------------------------------------------------
!                                                                    arange
!----------------------------------------------------------------------------

MODULE PROCEDURE arange_Int32
! Internal var
! INT64, because iend - istart and n can be too large for INT32
INTEGER(INT64) :: incr
INTEGER(INT64) :: i
INTEGER(INT64) :: n
incr = INT(INPUT(default=1_INT32, option=increment), INT64)
IF (incr .EQ. 0_INT64) ERROR STOP "ArangeUtility Arange: increment is zero"
! number of values of DO i = istart, iend, incr
n = (INT(iend, INT64) - INT(istart, INT64) + incr) / incr
n = MAX(n, 0_INT64)
ALLOCATE (Ans(n))
DO CONCURRENT(i=1:n)
  Ans(i) = INT(INT(istart, INT64) + (i - 1_INT64) * incr, INT32)
END DO
END PROCEDURE arange_Int32

!----------------------------------------------------------------------------
!                                                                    arange
!----------------------------------------------------------------------------

MODULE PROCEDURE arange_Int64
! Internal var
INTEGER(INT64) :: incr
INTEGER(INT64) :: i
INTEGER(INT64) :: n
incr = INPUT(default=1_Int64, option=increment)
IF (incr .EQ. 0_INT64) ERROR STOP "ArangeUtility Arange: increment is zero"
! The range is empty if incr points away from iend. This test avoids
! iend - istart + incr, which can overflow.
n = 0
IF ((incr .GT. 0 .AND. istart .LE. iend) .OR. &
    (incr .LT. 0 .AND. istart .GE. iend)) n = (iend - istart) / incr + 1
ALLOCATE (Ans(n))
DO CONCURRENT(i=1:n)
  Ans(i) = istart + (i - 1) * incr
END DO
END PROCEDURE arange_Int64

!----------------------------------------------------------------------------
!                                                                    arange
!----------------------------------------------------------------------------

MODULE PROCEDURE arange_real64
! internal var
REAL(REAL64) :: incr
REAL(REAL64) :: x
REAL(REAL64) :: tol
INTEGER(I4B) :: i
INTEGER(I4B) :: n
  !!
incr = INPUT(Default=1.0_REAL64, Option=increment)
  !!
IF (.NOT. ABS(incr) .GT. 0) THEN
  ERROR STOP "ArangeUtility Arange: increment is zero or NaN"
END IF
! tol is the round-off error of x
x = (iend - istart) / incr
tol = 4.0_REAL64 * EPSILON(x) * MAX(ABS(istart), ABS(iend)) / ABS(incr)
tol = MIN(tol, 0.5_REAL64)
n = FLOOR(MAX(x + tol, -1.0_REAL64)) + 1
ALLOCATE (Ans(n))
DO CONCURRENT(i=1:n)
  Ans(i) = istart + (i - 1) * incr
END DO
END PROCEDURE arange_real64

!----------------------------------------------------------------------------
!                                                                     arange
!----------------------------------------------------------------------------

MODULE PROCEDURE arange_real32
! internal var
REAL(REAL32) :: incr
REAL(REAL32) :: x
REAL(REAL32) :: tol
INTEGER(I4B) :: i
INTEGER(I4B) :: n
  !!
incr = INPUT(Default=1.0_REAL32, Option=increment)
  !!
IF (.NOT. ABS(incr) .GT. 0) THEN
  ERROR STOP "ArangeUtility Arange: increment is zero or NaN"
END IF
! tol is the round-off error of x
x = (iend - istart) / incr
tol = 4.0_REAL32 * EPSILON(x) * MAX(ABS(istart), ABS(iend)) / ABS(incr)
tol = MIN(tol, 0.5_REAL32)
n = FLOOR(MAX(x + tol, -1.0_REAL32)) + 1
ALLOCATE (Ans(n))
DO CONCURRENT(i=1:n)
  Ans(i) = istart + (i - 1) * incr
END DO
END PROCEDURE arange_real32

END SUBMODULE Methods
