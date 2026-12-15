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
USE GlobalData, ONLY: ZeroReal32
USE GlobalData, ONLY: ZeroReal64
IMPLICIT NONE

REAL(REAL32), PARAMETER :: tolReal32 = 1.0E-6_REAL32
!! absolute tolerance of the approx operators for REAL32
REAL(REAL64), PARAMETER :: tolReal64 = 1.0E-10_REAL64
!! absolute tolerance of the approx operators for REAL64

INTEGER(INT64), PARAMETER :: maxInt8 = INT(HUGE(1_INT8), kind=INT64)
!! largest INT8 integer
INTEGER(INT64), PARAMETER :: minInt8 = -maxInt8 - 1_INT64
!! smallest INT8 integer
INTEGER(INT64), PARAMETER :: maxInt16 = INT(HUGE(1_INT16), kind=INT64)
!! largest INT16 integer
INTEGER(INT64), PARAMETER :: minInt16 = -maxInt16 - 1_INT64
!! smallest INT16 integer
INTEGER(INT64), PARAMETER :: maxInt32 = INT(HUGE(1_INT32), kind=INT64)
!! largest INT32 integer
INTEGER(INT64), PARAMETER :: minInt32 = -maxInt32 - 1_INT64
!! smallest INT32 integer
INTEGER(INT64), PARAMETER :: minInt64 = -HUGE(1_INT64) - 1_INT64
!! smallest INT64 integer

CONTAINS

!----------------------------------------------------------------------------
!                                                                 APPROX
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeq_1
ans = (ABS(a - b) .LE. tolReal32)
END PROCEDURE approxeq_1

!----------------------------------------------------------------------------
!                                                                 APPROX
!----------------------------------------------------------------------------

MODULE PROCEDURE approxeq_2
ans = (ABS(a - b) .LE. tolReal64)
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
!                                                                    EqualTo
!----------------------------------------------------------------------------

MODULE PROCEDURE equalto_1
ans = (l1 .EQV. l2)
END PROCEDURE equalto_1

!----------------------------------------------------------------------------
!                                                                 NotEqualTo
!----------------------------------------------------------------------------

MODULE PROCEDURE notequalto_1
ans = (l1 .NEQV. l2)
END PROCEDURE notequalto_1

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE AssignChar1
INTEGER(I4B) :: tmpInt
CHARACTER(16) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i0)') tmpInt
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE AssignChar1

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE AssignChar2
INTEGER(I4B) :: tmpInt
CHARACTER(16) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i0)') tmpInt
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE AssignChar2

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE AssignChar3
INTEGER(I4B) :: tmpInt
CHARACTER(16) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i0)') tmpInt
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE AssignChar3

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE AssignChar4
INTEGER(I4B) :: tmpInt
CHARACTER(16) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i0)') tmpInt
READ (c, '(I'//TRIM(fmt)//')') i
END PROCEDURE AssignChar4

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE AssignChar5
INTEGER(I4B) :: tmpInt
CHARACTER(16) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i0)') tmpInt
READ (c, '(f'//TRIM(fmt)//'.0)') s
END PROCEDURE AssignChar5

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE AssignChar6
INTEGER(I4B) :: tmpInt
CHARACTER(16) :: fmt
tmpInt = LEN(c)
WRITE (fmt, '(i0)') tmpInt
READ (c, '(f'//TRIM(fmt)//'.0)') s
END PROCEDURE AssignChar6

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE AssignChar7
CHARACTER(*), PARAMETER :: upper = "TRUE", lower = "true"
CHARACTER(LEN(c)) :: tmp
INTEGER(I4B) :: ii, jj

tmp = ADJUSTL(c)
DO ii = 1, LEN(tmp)
  jj = INDEX(upper, tmp(ii:ii))
  IF (jj .GT. 0_I4B) tmp(ii:ii) = lower(jj:jj)
END DO

SELECT CASE (tmp)
CASE ("true", ".true.", "t", ".t.")
  b = .TRUE.
CASE DEFAULT
  b = .FALSE.
END SELECT
END PROCEDURE AssignChar7

!----------------------------------------------------------------------------
!                                                              CharToNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE CharToNumber1
INTEGER(INT64) :: val

i = 0_INT8
CALL ReadInteger(val=val, c=c, stat=stat)
IF (stat .NE. 0_I4B) RETURN

IF (val .LT. minInt8 .OR. val .GT. maxInt8) THEN
  stat = 1_I4B
  RETURN
END IF

i = INT(val, kind=INT8)
END PROCEDURE CharToNumber1

!----------------------------------------------------------------------------
!                                                              CharToNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE CharToNumber2
INTEGER(INT64) :: val

i = 0_INT16
CALL ReadInteger(val=val, c=c, stat=stat)
IF (stat .NE. 0_I4B) RETURN

IF (val .LT. minInt16 .OR. val .GT. maxInt16) THEN
  stat = 1_I4B
  RETURN
END IF

i = INT(val, kind=INT16)
END PROCEDURE CharToNumber2

!----------------------------------------------------------------------------
!                                                              CharToNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE CharToNumber3
INTEGER(INT64) :: val

i = 0_INT32
CALL ReadInteger(val=val, c=c, stat=stat)
IF (stat .NE. 0_I4B) RETURN

IF (val .LT. minInt32 .OR. val .GT. maxInt32) THEN
  stat = 1_I4B
  RETURN
END IF

i = INT(val, kind=INT32)
END PROCEDURE CharToNumber3

!----------------------------------------------------------------------------
!                                                              CharToNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE CharToNumber4
CALL ReadInteger(val=i, c=c, stat=stat)
END PROCEDURE CharToNumber4

!----------------------------------------------------------------------------
!                                                              CharToNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE CharToNumber5
INTEGER(I4B) :: first, last
CHARACTER(16) :: fmt
CHARACTER(256) :: msg

s = 0.0_REAL32
CALL GetRealBounds(c=c, first=first, last=last, stat=stat)
IF (stat .NE. 0_I4B) RETURN

WRITE (fmt, '(i0)') last - first + 1
READ (c(first:last), '(f'//TRIM(fmt)//'.0)', IOSTAT=stat, IOMSG=msg) s

! An overflow gives Infinity. The strings inf and nan have the letter n.
IF (stat .EQ. 0_I4B) THEN
  IF (ABS(s) .GT. HUGE(s) .AND. SCAN(c, "nN") .EQ. 0) stat = 1_I4B
END IF

IF (stat .NE. 0_I4B) s = 0.0_REAL32
END PROCEDURE CharToNumber5

!----------------------------------------------------------------------------
!                                                              CharToNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE CharToNumber6
INTEGER(I4B) :: first, last
CHARACTER(16) :: fmt
CHARACTER(256) :: msg

s = 0.0_REAL64
CALL GetRealBounds(c=c, first=first, last=last, stat=stat)
IF (stat .NE. 0_I4B) RETURN

WRITE (fmt, '(i0)') last - first + 1
READ (c(first:last), '(f'//TRIM(fmt)//'.0)', IOSTAT=stat, IOMSG=msg) s

! An overflow gives Infinity. The strings inf and nan have the letter n.
IF (stat .EQ. 0_I4B) THEN
  IF (ABS(s) .GT. HUGE(s) .AND. SCAN(c, "nN") .EQ. 0) stat = 1_I4B
END IF

IF (stat .NE. 0_I4B) s = 0.0_REAL64
END PROCEDURE CharToNumber6

!----------------------------------------------------------------------------
!                                                               ReadInteger
!----------------------------------------------------------------------------

! Reads an integer from a string and checks its range.
! It does not use READ, because READ does not report an overflow when the
! program is compiled with -fno-range-check.

PURE SUBROUTINE ReadInteger(val, c, stat)
  INTEGER(INT64), INTENT(OUT) :: val
  !! integer that receives the value, 0 if c is wrong
  CHARACTER(*), INTENT(IN) :: c
  !! string that holds the integer
  INTEGER(I4B), INTENT(OUT) :: stat
  !! 0 if c is a valid integer, otherwise 1

  INTEGER(INT64) :: total, digit
  INTEGER(I4B) :: first, last, ii
  LOGICAL(LGT) :: isNegative

  val = 0_INT64
  stat = 1_I4B

  first = VERIFY(c, " ")
  IF (first .EQ. 0_I4B) RETURN
  last = VERIFY(c, " ", BACK=.TRUE.)

  isNegative = c(first:first) .EQ. "-"
  IF (isNegative .OR. c(first:first) .EQ. "+") first = first + 1
  IF (first .GT. last) RETURN
  IF (VERIFY(c(first:last), "0123456789") .NE. 0) RETURN

  ! total is the negative of the number, because minInt64 has no positive
  ! counterpart.
  total = 0_INT64
  DO ii = first, last
    digit = INT(IACHAR(c(ii:ii)) - IACHAR("0"), kind=INT64)
    IF (total .LT. (minInt64 + digit) / 10_INT64) RETURN
    total = total * 10_INT64 - digit
  END DO

  IF (isNegative) THEN
    val = total
  ELSE
    IF (total .EQ. minInt64) RETURN
    val = -total
  END IF

  stat = 0_I4B
END SUBROUTINE ReadInteger

!----------------------------------------------------------------------------
!                                                             GetRealBounds
!----------------------------------------------------------------------------

! Finds the first and the last nonblank character of a string that holds a
! real number. READ skips blanks inside the number and can stop at a comma
! or a semicolon, so such a string is wrong input.

PURE SUBROUTINE GetRealBounds(c, first, last, stat)
  CHARACTER(*), INTENT(IN) :: c
  !! string that holds the real number
  INTEGER(I4B), INTENT(OUT) :: first
  !! index of the first nonblank character, 0 if c is blank
  INTEGER(I4B), INTENT(OUT) :: last
  !! index of the last nonblank character, 0 if c is blank
  INTEGER(I4B), INTENT(OUT) :: stat
  !! 0 if the text between first and last can be read, otherwise 1

  stat = 1_I4B
  first = VERIFY(c, " ")
  last = VERIFY(c, " ", BACK=.TRUE.)
  IF (first .EQ. 0_I4B) RETURN
  IF (SCAN(c(first:last), " ,;") .EQ. 0) stat = 0_I4B
END SUBROUTINE GetRealBounds

!----------------------------------------------------------------------------
!                                                                  IsNumeric
!----------------------------------------------------------------------------

MODULE PROCEDURE isNumeric
INTEGER(I4B) :: pos, last, n, total

bool = .FALSE.

pos = VERIFY(char_str, " ")
IF (pos .EQ. 0_I4B) RETURN
last = VERIFY(char_str, " ", BACK=.TRUE.)

! Sign and digits before the decimal point
IF (SCAN(char_str(pos:pos), "+-") .NE. 0) pos = pos + 1
total = CountDigits(char_str(pos:last))
pos = pos + total

! Decimal point and digits after it
IF (INDEX(char_str(pos:last), ".") .EQ. 1) THEN
  pos = pos + 1
  n = CountDigits(char_str(pos:last))
  pos = pos + n
  total = total + n
END IF

IF (total .EQ. 0_I4B) RETURN

bool = pos .GT. last
IF (bool) RETURN

! Exponent
IF (SCAN(char_str(pos:pos), "eEdD") .EQ. 0) RETURN
pos = pos + 1
IF (SCAN(char_str(pos:last), "+-") .EQ. 1) pos = pos + 1
n = CountDigits(char_str(pos:last))
bool = (n .GT. 0_I4B) .AND. (pos + n .GT. last)
END PROCEDURE isNumeric

!----------------------------------------------------------------------------
!                                                               CountDigits
!----------------------------------------------------------------------------

! Returns the number of digits at the start of a string.

PURE FUNCTION CountDigits(c) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: c
  !! string to check
  INTEGER(I4B) :: ans
  !! number of digits before the first character that is not a digit

  ans = VERIFY(c, "0123456789")
  IF (ans .EQ. 0_I4B) THEN
    ans = LEN(c)
  ELSE
    ans = ans - 1_I4B
  END IF
END FUNCTION CountDigits

END SUBMODULE Methods
