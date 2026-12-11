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

SUBMODULE(ApproxUtility) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE GlobalData, ONLY: ZeroReal32
USE GlobalData, ONLY: ZeroReal64
IMPLICIT NONE

REAL(REAL32), PARAMETER :: tolReal32 = 1.0E-6_REAL32
!! absolute tolerance of the approx operators for REAL32
REAL(REAL64), PARAMETER :: tolReal64 = 1.0E-10_REAL64
!! absolute tolerance of the approx operators for REAL64

CONTAINS

!----------------------------------------------------------------------------
!                                                                 APPROX
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeq_1
ans = (ABS(a - b) .LE. tolReal64)
END PROCEDURE approxeq_1

!----------------------------------------------------------------------------
!                                                                 APPROX
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeq_2
ans = (ABS(a - b) .LE. tolReal32)
END PROCEDURE approxeq_2

!----------------------------------------------------------------------------
!                                                                 APPROXR
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeqr_1
REAL(REAL32) :: eps
eps = ZeroReal32 + MAX(ABS(a), ABS(b)) * ZeroReal32
ans = (ABS(a - b) .LE. eps)
END PROCEDURE approxeqr_1

!----------------------------------------------------------------------------
!                                                                 APPROXR
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeqr_2
REAL(REAL64) :: eps
eps = ZeroReal64 + MAX(ABS(a), ABS(b)) * ZeroReal64
ans = (ABS(a - b) .LE. eps)
END PROCEDURE approxeqr_2

!----------------------------------------------------------------------------
!                                                                 APPROXEQF
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeqf_1
LOGICAL(LGT) :: isok

! NaN and Infinity have no distance in ULP. The test is also false for NaN.
isok = (ABS(a) .LE. HUGE(a)) .AND. (ABS(b) .LE. HUGE(b))
IF (.NOT. isok) THEN
  ans = (a .EQ. b)
  RETURN
END IF

! The sign bit also tells -0.0 from 0.0, so the subtraction of the
! integers cannot overflow.
isok = SIGN(1.0_REAL32, a) * SIGN(1.0_REAL32, b) < 0.0_REAL32

IF (isok) THEN
  ans = a.APPROXEQ.b
ELSE
  ans = (ABS(TRANSFER(a, 1_INT32) - TRANSFER(b, 1_INT32)) <= 10_INT32)
END IF
END PROCEDURE approxeqf_1

!----------------------------------------------------------------------------
!                                                                 APPROXEQF
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeqf_2
LOGICAL(LGT) :: isok

! NaN and Infinity have no distance in ULP. The test is also false for NaN.
isok = (ABS(a) .LE. HUGE(a)) .AND. (ABS(b) .LE. HUGE(b))
IF (.NOT. isok) THEN
  ans = (a .EQ. b)
  RETURN
END IF

! The sign bit also tells -0.0 from 0.0, so the subtraction of the
! integers cannot overflow.
isok = SIGN(1.0_REAL64, a) * SIGN(1.0_REAL64, b) < 0.0_REAL64

IF (isok) THEN
  ans = a.APPROXEQ.b
ELSE
  ans = (ABS(TRANSFER(a, 1_INT64) - TRANSFER(b, 1_INT64)) <= 10_INT64)
END IF
END PROCEDURE approxeqf_2

!----------------------------------------------------------------------------
!                                                                 APPROXLE
!----------------------------------------------------------------------------

MODULE PROCEDURE approxle_1
ans = (r1 - r2 .LE. tolReal32)
END PROCEDURE approxle_1

!----------------------------------------------------------------------------
!                                                                 APPROXLE
!----------------------------------------------------------------------------

MODULE PROCEDURE approxle_2
ans = (r1 - r2 .LE. tolReal64)
END PROCEDURE approxle_2

!----------------------------------------------------------------------------
!                                                                   APPROXGE
!----------------------------------------------------------------------------

MODULE PROCEDURE approxge_1
ans = (r2 - r1 .LE. tolReal32)
END PROCEDURE approxge_1

!----------------------------------------------------------------------------
!                                                                   APPROXGE
!----------------------------------------------------------------------------

MODULE PROCEDURE approxge_2
ans = (r2 - r1 .LE. tolReal64)
END PROCEDURE approxge_2

!----------------------------------------------------------------------------
!                                                                     SOFTEQ
!----------------------------------------------------------------------------

MODULE PROCEDURE softeq_1
ans = (ABS(r1 - r2) .LE. tol)
END PROCEDURE softeq_1

!----------------------------------------------------------------------------
!                                                                     SOFTEQ
!----------------------------------------------------------------------------

MODULE PROCEDURE softeq_2
ans = (ABS(r1 - r2) .LE. tol)
END PROCEDURE softeq_2

!----------------------------------------------------------------------------
!                                                                   SOFTEQR
!----------------------------------------------------------------------------

MODULE PROCEDURE softeqr_1
REAL(REAL32) :: eps
eps = ZeroReal32 + MAX(ABS(r1), ABS(r2)) * tol
ans = (ABS(r1 - r2) .LE. eps)
END PROCEDURE softeqr_1

!----------------------------------------------------------------------------
!                                                                   SOFTEQR
!----------------------------------------------------------------------------

MODULE PROCEDURE softeqr_2
REAL(REAL64) :: eps
eps = ZeroReal64 + MAX(ABS(r1), ABS(r2)) * tol
ans = (ABS(r1 - r2) .LE. eps)
END PROCEDURE softeqr_2

!----------------------------------------------------------------------------
!                                                                    SOFTLE
!----------------------------------------------------------------------------

MODULE PROCEDURE softle_1
ans = (r1 .LE. r2 + tol)
END PROCEDURE softle_1

!----------------------------------------------------------------------------
!                                                                    SOFTLE
!----------------------------------------------------------------------------

MODULE PROCEDURE softle_2
ans = (r1 .LE. r2 + tol)
END PROCEDURE softle_2

!----------------------------------------------------------------------------
!                                                                     SOFTLT
!----------------------------------------------------------------------------

MODULE PROCEDURE softlt_1
ans = (r1 < r2 - tol)
END PROCEDURE softlt_1

!----------------------------------------------------------------------------
!                                                                     SOFTLT
!----------------------------------------------------------------------------

MODULE PROCEDURE softlt_2
ans = (r1 < r2 - tol)
END PROCEDURE softlt_2

!----------------------------------------------------------------------------
!                                                                     SOFTGE
!----------------------------------------------------------------------------

MODULE PROCEDURE softge_1
ans = (r1 + tol .GE. r2)
END PROCEDURE softge_1

!----------------------------------------------------------------------------
!                                                                     SOFTGE
!----------------------------------------------------------------------------

MODULE PROCEDURE softge_2
ans = (r1 + tol .GE. r2)
END PROCEDURE softge_2

!----------------------------------------------------------------------------
!                                                                     SOFTGT
!----------------------------------------------------------------------------

MODULE PROCEDURE softgt_1
ans = (r1 > r2 + tol)
END PROCEDURE softgt_1

!----------------------------------------------------------------------------
!                                                                     SOFTGT
!----------------------------------------------------------------------------

MODULE PROCEDURE softgt_2
ans = (r1 > r2 + tol)
END PROCEDURE softgt_2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE equalto_logical
ans = (l1 .EQV. l2)
END PROCEDURE equalto_logical

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE notequalto_logical
ans = (l1 .NEQV. l2)
END PROCEDURE notequalto_logical

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE assign_char_to_Int8
INTEGER(I4B) :: tmpInt
CHARACTER(4) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i4)') tmpInt
fmt = ADJUSTL(fmt)
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE assign_char_to_Int8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE assign_char_to_Int16
INTEGER(I4B) :: tmpInt
CHARACTER(4) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i4)') tmpInt
fmt = ADJUSTL(fmt)
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE assign_char_to_Int16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE assign_char_to_Int32
INTEGER(I4B) :: tmpInt
CHARACTER(4) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i4)') tmpInt
fmt = ADJUSTL(fmt)
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE assign_char_to_Int32

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE assign_char_to_Int64
INTEGER(I4B) :: tmpInt
CHARACTER(4) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i4)') tmpInt
fmt = ADJUSTL(fmt)
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE assign_char_to_Int64

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE assign_char_to_bool
b = (c == 'true')
END PROCEDURE assign_char_to_bool

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE assign_char_to_real32
INTEGER(I4B) :: tmpInt
CHARACTER(4) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i4)') tmpInt
fmt = ADJUSTL(fmt)
READ (c, '(f'//TRIM(fmt)//'.0)') s
END PROCEDURE assign_char_to_real32

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE assign_char_to_real64
INTEGER(I4B) :: tmpInt
CHARACTER(4) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i4)') tmpInt
fmt = ADJUSTL(fmt)
READ (c, '(f'//TRIM(fmt)//'.0)') s
END PROCEDURE assign_char_to_real64

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE isNumeric
INTEGER(I4B) :: i, val, tsize

tsize = LEN(char_str)

IF (tsize < 1) THEN
  bool = math%no
  RETURN
END IF

bool = .FALSE.
char_loop: DO i = 1, tsize
  ! 0-9 are represented by ASCII codes 48-57
  val = IACHAR(char_str(i:i))
  bool = (val > 47 .AND. val < 58)
  IF (.NOT. bool) THEN
    ! If any character isn't between those codes, it isn't an integer
    EXIT char_loop
  END IF
END DO char_loop
END PROCEDURE isNumeric

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
