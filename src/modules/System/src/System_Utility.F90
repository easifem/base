! This module is mainly taken from the source:
! https://github.com/urbanjost/M_system.
! The original name of the program has been changed
! from M_SYSTEM to System_Method.
! This is to confirm to the coding sytles of easifem.
! Original program has been re-organized into module and submodule.
! If you are using easifem for getting methods defined in this
! module, then please use M_System module by using the above link.
! We would like to thank the original author Urban Jost for creating
! This useful module.

!> author: John S. Urban
! date: 2026-02-04
! summary: Helper routines for strings, time and integers used by the
!   System modules
!
! This module holds small helpers that the other System modules use
! when they call C routines.
!
! - Convert between Fortran strings and C strings:
!   [[Arr2Str]], [[C2F_String]] and [[Str2_Carr]].
! - Get the current time: [[TimeStamp]].
! - Match a string against a pattern with wildcards: [[Matchw]].
! - Convert an integer of any kind to a 64-bit integer:
!   [[Anyinteger_to_64bit]].

MODULE System_Utility
USE ISO_C_BINDING, ONLY: C_INT
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_CHAR
USE GlobalData, ONLY: INT64
IMPLICIT NONE

PRIVATE

PUBLIC :: Anyinteger_to_64bit
PUBLIC :: Matchw
PUBLIC :: Str2_Carr
PUBLIC :: Arr2Str
PUBLIC :: C2F_String
PUBLIC :: TimeStamp

!----------------------------------------------------------------------------
!                                                     Arr2Str@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-07
! summary: Convert a C character array into a Fortran string
!
! This function copies the characters of `array` into `string`.
! It stops at the first null character, `CHAR(0)`.
! The rest of `string` holds blanks.
!
! If `array` has no null character, `string` holds all of `array`.
!
! Returns:
!   `string` : `CHARACTER(SIZE(array))` - Fortran string
!
! Examples
!
! - [test 1](|base|System/examples/Arr2Str_test_1.F90)
!
! See also: [[Str2_Carr]], [[C2F_String]]

INTERFACE
  MODULE PURE FUNCTION Arr2Str(array) RESULT(string)
    CHARACTER(len=1), INTENT(IN) :: array(:)
    !! character array, usually ends with a null character
    CHARACTER(len=SIZE(array)) :: string
    !! Fortran string with the same length as `array`
  END FUNCTION Arr2Str
END INTERFACE

!----------------------------------------------------------------------------
!                                                  C2F_String@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Convert a C string pointer into a Fortran string
!
! This function reads the C string that `c_string_pointer` points to.
! It returns the characters before the terminating null character.
!
! The C function `strlen` gives the length, so the string can have
! any length.
!
! @warning
! `c_string_pointer` must point to a null-terminated C string.
! Otherwise the function reads memory it does not own.
! @endwarning
!
! If `c_string_pointer` is null, the result is one null character.
! Its length is 1.
!
! Returns:
!   `f_string` : `CHARACTER(:), ALLOCATABLE` - Fortran string
!
! Examples
!
! - [test 1](|base|System/examples/C2F_String_test_1.F90)
! - [test 2](|base|System/examples/C2F_String_test_2.F90)
!
! See also: [[Str2_Carr]], [[Arr2Str]]

INTERFACE
  MODULE FUNCTION C2F_String(c_string_pointer) RESULT(f_string)
    TYPE(C_PTR), INTENT(IN) :: c_string_pointer
    !! pointer to a null-terminated C string
    CHARACTER(:), ALLOCATABLE :: f_string
    !! Fortran string without the terminating null character
  END FUNCTION C2F_String
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Str2_Carr@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Convert a Fortran string into a C character array
!
! This function copies every character of `string` into `array`,
! trailing blanks included, and adds a null character at the end.
! Every element of `array` is set.
!
! @note
! Trailing blanks are kept. Pass `TRIM(string)` to drop them, for
! example for a path name.
! @endnote
!
! Returns:
!   `array` : `CHARACTER(1, C_CHAR)` - array of size `LEN(string) + 1`
!
! Examples
!
! - [test 1](|base|System/examples/Str2_Carr_test_1.F90)
!
! See also: [[Arr2Str]], [[C2F_String]]

INTERFACE
  MODULE PURE FUNCTION Str2_Carr(string) RESULT(array)
    CHARACTER(*), INTENT(in) :: string
    !! Fortran string to convert
    CHARACTER(len=1, kind=C_CHAR) :: array(LEN(string) + 1)
    !! C character array, size `LEN(string) + 1`
  END FUNCTION Str2_Carr
END INTERFACE

!----------------------------------------------------------------------------
!                                                   TimeStamp@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Get the current time as seconds since the epoch
!
! This function returns the current time in seconds since
! 1970-01-01 00:00:00 UTC.
!
! Returns:
!   `epoch` : `INTEGER(8)` - seconds since the epoch
!
! Examples
!
! - [test 1](|base|System/examples/TimeStamp_test_1.F90)

INTERFACE
  MODULE FUNCTION TimeStamp() RESULT(epoch)
    INTEGER(kind=8) :: epoch
    !! seconds since the epoch
  END FUNCTION TimeStamp
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Matchw@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Match a string against a pattern with wildcards
!
! This function returns `.TRUE.` if `tame` matches the pattern `wild`.
! The pattern can hold two wildcards.
!
! - `*` matches any run of characters, including none.
! - `?` matches exactly one character.
!
! The whole of `tame` must match the whole of `wild`.
! Trailing blanks count as characters, so trim the strings first if
! they should not count.
!
! The function only reads characters inside both strings. It needs no
! end character and allocates no memory.
!
! Returns:
!   `Matchw` : `LOGICAL` - `.TRUE.` if `tame` matches `wild`
!
! Examples
!
! - [test 1](|base|System/examples/Matchw_test_1.F90)
! - [test 2](|base|System/examples/Matchw_test_2.F90)
! - [test 3](|base|System/examples/Matchw_test_3.F90)

INTERFACE
  MODULE FUNCTION Matchw(tame, wild)
    LOGICAL :: Matchw
    !! `.TRUE.` if the string matches the pattern
    CHARACTER(*), INTENT(IN) :: tame
    !! string without wildcards
    CHARACTER(*), INTENT(IN) :: wild
    !! pattern that may hold the wildcards `*` and `?`
  END FUNCTION Matchw
END INTERFACE

!----------------------------------------------------------------------------
!                                         Anyinteger_to_64bit@UtilityMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-02-05
! summary: Convert an integer of any kind to a 64-bit integer
!
! This function converts `intin` to `INTEGER(INT64)`.
! It lets a procedure accept integer arguments of different kinds.
! The result equals `INT(intin, kind=INT64)`.
!
! @warning
! `intin` must be an integer of kind `INT8`, `INT16`, `INT32` or
! `INT64`. For any other type, such as a real, the program stops with
! `ERROR STOP` and a message. [[SystemProcess_Method:System_Perm]],
! `System_Getgrgid` and `System_Getpwuid` pass their argument here, so
! the same rule holds for them.
! @endwarning
!
! Returns:
!   `ii38` : `INTEGER(INT64)` - value of `intin`
!
! Examples
!
! - [test 1](|base|System/examples/Anyinteger_to_64bit_test_1.F90)

INTERFACE
  MODULE PURE ELEMENTAL FUNCTION Anyinteger_to_64bit(intin) RESULT(ii38)
    CLASS(*), INTENT(in) :: intin
    !! integer to convert, of kind `INT8`, `INT16`, `INT32` or `INT64`
    INTEGER(INT64) :: ii38
    !! the value of `intin` as `INTEGER(INT64)`
  END FUNCTION Anyinteger_to_64bit
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE System_Utility
