! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

SUBMODULE(System_Utility) Methods
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_ASSOCIATED
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_F_POINTER
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT8
USE SystemInterface, ONLY: System_Time

IMPLICIT NONE

INTERFACE
  FUNCTION C_Strlen(str) RESULT(ans) BIND(C, name="strlen")
    IMPORT :: C_PTR, C_SIZE_T
    TYPE(C_PTR), VALUE, INTENT(IN) :: str
    !! pointer to a null-terminated C string
    INTEGER(C_SIZE_T) :: ans
    !! number of characters before the null character
  END FUNCTION C_Strlen
END INTERFACE

CONTAINS

!----------------------------------------------------------------------------
!                                                                C2F_String
!----------------------------------------------------------------------------

MODULE PROCEDURE C2F_String
CHARACTER(kind=C_CHAR), POINTER :: char_array_pointer(:)
INTEGER :: i
INTEGER :: length

IF (.NOT. C_ASSOCIATED(c_string_pointer)) THEN
  f_string = C_NULL_CHAR
  RETURN
END IF

length = INT(C_Strlen(c_string_pointer))
ALLOCATE (CHARACTER(len=length) :: f_string)
IF (length .EQ. 0) RETURN

CALL C_F_POINTER(c_string_pointer, char_array_pointer, [length])

DO i = 1, length
  f_string(i:i) = char_array_pointer(i)
END DO
END PROCEDURE C2F_String

!----------------------------------------------------------------------------
!                                                                   Str2_Carr
!----------------------------------------------------------------------------

MODULE PROCEDURE Str2_Carr
INTEGER :: i, n

n = LEN(string)
DO i = 1, n
  array(i) = string(i:i)
END DO
array(n + 1) = C_NULL_CHAR
END PROCEDURE Str2_Carr

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Timestamp
epoch = System_Time(C_NULL_PTR)
END PROCEDURE Timestamp

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Arr2Str
INTEGER :: i

string = ' '
DO i = 1, SIZE(array)
  IF (array(i) .EQ. CHAR(0)) THEN
    EXIT
  ELSE
    string(i:i) = array(i)
  END IF
END DO
END PROCEDURE Arr2Str

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Matchw
INTEGER :: tameLen, wildLen, ti, wi, starWild, starTame

! Two-index match. starWild is the position of the last `*` in wild,
! starTame the position in tame where that `*` match now ends. On a
! mismatch, the `*` takes one more character and the match restarts.
! Indices never pass the ends of the strings.
tameLen = LEN(tame)
wildLen = LEN(wild)
ti = 1
wi = 1
starWild = 0
starTame = 0

tameLoop: DO WHILE (ti .LE. tameLen)
  IF (wi .LE. wildLen) THEN
    IF (wild(wi:wi) .EQ. '*') THEN
      starWild = wi
      starTame = ti
      wi = wi + 1
      CYCLE tameLoop
    END IF
    IF (wild(wi:wi) .EQ. '?' .OR. wild(wi:wi) .EQ. tame(ti:ti)) THEN
      ti = ti + 1
      wi = wi + 1
      CYCLE tameLoop
    END IF
  END IF

  IF (starWild .EQ. 0) THEN
    Matchw = .FALSE.
    RETURN
  END IF

  starTame = starTame + 1
  ti = starTame
  wi = starWild + 1
END DO tameLoop

! tame is used up; only `*` may be left in wild
starLoop: DO WHILE (wi .LE. wildLen)
  IF (wild(wi:wi) .NE. '*') EXIT starLoop
  wi = wi + 1
END DO starLoop

Matchw = wi .GT. wildLen
END PROCEDURE Matchw

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Anyinteger_to_64bit
SELECT TYPE (intin)
TYPE IS (INTEGER(INT8))
  ii38 = INT(intin, kind=INT64)

TYPE IS (INTEGER(INT16))
  ii38 = INT(intin, kind=INT64)

TYPE IS (INTEGER(INT32))
  ii38 = INT(intin, kind=INT64)

TYPE IS (INTEGER(INT64))
  ii38 = intin

CLASS DEFAULT
  ! Fortran 2018 allows ERROR STOP in a pure procedure
  ii38 = 0_INT64
  ERROR STOP "Anyinteger_to_64bit: intin must be an integer of kind "// &
    "INT8, INT16, INT32 or INT64"
END SELECT
END PROCEDURE Anyinteger_to_64bit

!----------------------------------------------------------------------------
!                                                            Include Error
!----------------------------------------------------------------------------

END SUBMODULE Methods
