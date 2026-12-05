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

MODULE CInterface
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIGNED_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SHORT
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_DOUBLE
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LONG
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LONG_LONG
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT8_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT16_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT32_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT64_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_LEAST8_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_LEAST16_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_LEAST32_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_LEAST64_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_FAST8_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_FAST16_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_FAST32_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INT_FAST64_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INTMAX_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_INTPTR_T
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_ASSOCIATED
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_F_POINTER
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR_PTR => C_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CONST_CHAR_PTR => C_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_void_ptr => C_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CONST_VOID_PTR => C_PTR
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: C_CHAR_PTR, C_VOID_PTR, C_CONST_CHAR_PTR, C_CONST_VOID_PTR
PUBLIC :: CString

INTEGER(I4B), PUBLIC, PARAMETER :: C_ENUM = C_INT
!! a C enum may not always be a standard C int

CHARACTER(1, KIND=C_CHAR), PUBLIC, PARAMETER :: NUL = C_NULL_CHAR
!! C string terminator alais using the 3-letter ASCII name.
!! The C_ prefix is not used because it is just an ASCII character.
!! In C, "char" is distinct from "signed char", unlike integers.
!! The plain "char" type is specific for text/string values, whereas
!! "signed char" should indicate 1-byte integer data.
!! Most ISO-C systems have wide chars "wchar_t", but Fortran compilers
!! have limited support for different character kinds. UTF encoding
!! adds more complexity. This should be updated as Fortran compilers
!! include support for more character types.
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED = C_INT
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_SHORT = C_SHORT
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_LONG = C_LONG
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_LONG_LONG = C_LONG_LONG
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_CHAR = C_SIGNED_CHAR
INTEGER(I4B), PUBLIC, PARAMETER :: C_SSIZE_T = C_SIZE_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT8_T = C_INT8_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT16_T = C_INT16_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT32_T = C_INT32_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT64_T = C_INT64_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_LEAST8_T = C_INT_LEAST8_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_LEAST16_T = C_INT_LEAST16_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_LEAST32_T = C_INT_LEAST32_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_LEAST64_T = C_INT_LEAST64_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_FAST8_T = C_INT_FAST8_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_FAST16_T = C_INT_FAST16_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_FAST32_T = C_INT_FAST32_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINT_FAST64_T = C_INT_FAST64_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_UINTMAX_T = C_INTMAX_T
INTEGER(I4B), PUBLIC, PARAMETER :: C_SHORT_INT = C_SHORT
INTEGER(I4B), PUBLIC, PARAMETER :: C_LONG_INT = C_LONG
INTEGER(I4B), PUBLIC, PARAMETER :: C_LONG_LONG_INT = C_LONG_LONG
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_INT = C_UNSIGNED
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_SHORT_INT = C_SHORT
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_LONG_INT = C_LONG
INTEGER(I4B), PUBLIC, PARAMETER :: C_UNSIGNED_LONG_LONG_INT = C_LONG_LONG

PUBLIC :: C_Memcpy
PUBLIC :: C_Memmove
PUBLIC :: C_Memset
PUBLIC :: C_Memcmp
PUBLIC :: C_Memchr
PUBLIC :: C_Strcpy
PUBLIC :: C_Strncpy
PUBLIC :: C_Strcat
PUBLIC :: C_Strncat
PUBLIC :: C_Strcmp
PUBLIC :: C_Strncmp
PUBLIC :: C_Strlen
PUBLIC :: C_Calloc
PUBLIC :: C_Malloc
PUBLIC :: C_Free
PUBLIC :: C_Realloc
PUBLIC :: C_Associated_Pure
PUBLIC :: C_F_String
PUBLIC :: C_Strlen_Safe
PUBLIC :: C_String_Value
PUBLIC :: C_String_Alloc
PUBLIC :: C_String_Free
PUBLIC :: FString
PUBLIC :: F_C_String
PUBLIC :: F_C_String_Dup
PUBLIC :: C_Ptr_To_Int_Vec
PUBLIC :: C_Ptr_To_Real_Vec
PUBLIC :: C2Fortran
PUBLIC :: optval_c_int
PUBLIC :: optval_c_size_t
PUBLIC :: optval_c_double
PUBLIC :: optval_c_bool
PUBLIC :: ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                                 C_F_String
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: Copy a C string to a Fortran string.
!
! Copies a C string to a Fortran string and fills the rest with blanks.
! The copy stops at the first `NUL` character or when the Fortran string
! is full.
!
! The call is `CALL C_F_String(F_string, C_string)`. The output
! `F_string` always comes first. `C_string` has two forms.
!
! 1. A `C_CHAR_PTR` pointer. A null pointer gives a blank `F_string`.
!    See [[F_String_Assign_C_String]].
! 2. An array of single characters. The copy also stops at the end of
!    the array. See [[C_F_String_Chars]].
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_F_String_test_1.F90)
! - [test 2](|base|CInterface/examples/C_F_String_test_2.F90)
! - [test 3](|base|CInterface/examples/C_F_String_test_3.F90)
! - [test 4](|base|CInterface/examples/C_F_String_test_4.F90)
! - [test 5](|base|CInterface/examples/C_F_String_test_5.F90)

INTERFACE C_F_String
  MODULE PROCEDURE F_String_Assign_C_String, C_F_String_Chars
END INTERFACE C_F_String

!----------------------------------------------------------------------------
!                                                                  Assignment
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Assign a C string pointer to a Fortran string.
!
! Writes `F_string = C_string`, where `C_string` is a `C_CHAR_PTR`
! pointer. It copies the C string into `F_string` and fills the rest
! with blanks. A null pointer gives a blank `F_string`.
!
! Examples
!
! - [test 1](|base|CInterface/examples/Assignment_test_1.F90)
!
! See also: [[F_String_Assign_C_String]], [[C_F_String]]

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE F_String_Assign_C_String
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                                    FString
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: Get a Fortran string from a C string.
!
! Returns the text of a C string as a Fortran string.
! The result stops before the first `NUL`.
!
! The argument `C_string` has two forms.
!
! 1. An array of single characters. See [[FString1]].
! 2. A scalar character string, such as the result of [[CString]].
!    See [[FString2]].
!
! So `FString(CString(x))` returns `TRIM(x)`.
!
! Examples
!
! - [test 1](|base|CInterface/examples/FString_test_1.F90)
!   with a character array
! - [test 2](|base|CInterface/examples/FString_test_2.F90)
!   with a scalar string
!
! See also: [[FString1]], [[FString2]], [[C_F_String]]

INTERFACE FString
  MODULE PROCEDURE FString1, FString2
END INTERFACE FString

!----------------------------------------------------------------------------
!                                                                  F_C_String
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: Copy a Fortran string to a C string.
!
! Copies a Fortran string into memory owned by the caller and ends it
! with `NUL`. The call is `CALL F_C_String(F_string, C_string)`, with an
! optional third argument `C_string_len`.
!
! The argument `C_string` has two forms.
!
! 1. A `C_CHAR_PTR` pointer. See [[F_C_String_Ptr]].
! 2. An array of single characters. See [[F_C_String_Chars]].
!
! Examples
!
! - [test 1](|base|CInterface/examples/F_C_String_test_1.F90)
!
! See also: [[F_C_String_Dup]], [[CString]]

INTERFACE F_C_STRING
  MODULE PROCEDURE F_C_STRING_CHARS, F_C_STRING_PTR
END INTERFACE F_C_STRING

!----------------------------------------------------------------------------
!                                                           C_Ptr_To_Int_Vec
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of integers into a Fortran vector.
!
! Generic name for `C_Ptr_To_Int8_Vec`, `C_Ptr_To_Int16_Vec`,
! `C_Ptr_To_Int32_Vec` and `C_Ptr_To_Int64_Vec`.
! The kind of `vec` selects the routine.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Ptr_To_Int_Vec_test_1.F90)
! - [test 2](|base|CInterface/examples/C_Ptr_To_Int_Vec_test_2.F90)
!
! See also: [[C_Ptr_To_Real_Vec]]

INTERFACE C_Ptr_To_Int_Vec
  MODULE PROCEDURE C_Ptr_To_Int8_Vec, C_Ptr_To_Int16_Vec, &
    C_Ptr_To_Int32_Vec, C_Ptr_To_Int64_Vec
END INTERFACE C_Ptr_To_Int_Vec

!----------------------------------------------------------------------------
!                                                          C_Ptr_To_Real_Vec
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of reals into a Fortran vector.
!
! Generic name for `C_Ptr_To_Real32_Vec` and `C_Ptr_To_Real64_Vec`.
! The kind of `vec` selects the routine.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Ptr_To_Real_Vec_test_1.F90)
! - [test 2](|base|CInterface/examples/C_Ptr_To_Real_Vec_test_2.F90)
!
! See also: [[C_Ptr_To_Int_Vec]]

INTERFACE C_Ptr_To_Real_Vec
  MODULE PROCEDURE C_Ptr_To_Real32_Vec, C_Ptr_To_Real64_Vec
END INTERFACE C_Ptr_To_Real_Vec

!----------------------------------------------------------------------------
!                                                                  C2Fortran
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Generic name to convert C data to Fortran data.
!
! Copies C data into Fortran data. It has three uses.
!
! 1. Copy a C array of `INT8`, `INT16`, `INT32` or `INT64` values into
!    a Fortran integer vector.
! 2. Copy a C array of `REAL32` or `REAL64` values into a Fortran real
!    vector.
! 3. Copy a C string into a Fortran string.
!
! The types of the arguments select the specific procedure.
! The output always comes first: `CALL C2Fortran(out, cdata)`.
!
! @note
! The routine does not free the memory behind the C pointer.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/C2Fortran_test_1.F90)
! - [test 5](|base|CInterface/examples/C_F_String_test_5.F90)
!   for strings
!
! See also: [[C_Ptr_To_Int_Vec]], [[C_Ptr_To_Real_Vec]],
! [[C_F_String]]

INTERFACE C2Fortran
  MODULE PROCEDURE C_Ptr_To_Int8_Vec, C_Ptr_To_Int16_Vec, &
    C_Ptr_To_Int32_Vec, C_Ptr_To_Int64_Vec, C_Ptr_To_Real32_Vec, &
    C_Ptr_To_Real64_Vec, F_String_Assign_C_String, &
    C_F_String_Chars
END INTERFACE C2Fortran

!----------------------------------------------------------------------------
!                                                                optval_c_int
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Generic name to return an optional value as `C_INT`.
!
! Returns `option` if it is present.
! Otherwise it returns `default`.
! It helps to pass optional Fortran arguments to C functions.
!
! The idea comes from the Fortran API of
! [gmsh](https://gitlab.onelab.info/gmsh/gmsh/-/blob/master/api/gmsh.f90).
!
! Examples
!
! - [test 1](|base|CInterface/examples/optval_c_int_test_1.F90)
!
! See also: [[optval_c_int_1]]

INTERFACE optval_c_int
  MODULE PROCEDURE optval_c_int_1
END INTERFACE optval_c_int

!----------------------------------------------------------------------------
!                                                              optval_c_size_t
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Generic name to return an optional value as `C_SIZE_T`.
!
! Returns `option` if it is present.
! Otherwise it returns `default`.
! The result has the kind `C_SIZE_T`.
!
! The arguments are either both `INT32` or both `INT64`.
! So `I4B` and `C_SIZE_T` arguments work with any integer kind setting.
! The two arguments must have the same kind.
!
! Examples
!
! - [test 1](|base|CInterface/examples/optval_c_size_t_test_1.F90)
!   with `I4B` and `C_SIZE_T` arguments
! - [test 2](|base|CInterface/examples/optval_c_size_t_test_2.F90)
!   with `INT32` and `INT64` arguments
!
! See also: [[optval_c_size_t_1]], [[optval_c_size_t_2]]

INTERFACE optval_c_size_t
  MODULE PROCEDURE optval_c_size_t_1, optval_c_size_t_2
END INTERFACE optval_c_size_t

!----------------------------------------------------------------------------
!                                                             optval_c_double
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Generic name to return an optional value as `C_DOUBLE`.
!
! Returns `option` if it is present.
! Otherwise it returns `default`, converted to `C_DOUBLE`.
!
! The `default` argument is either `REAL32` or `REAL64`.
! The `option` argument always has the kind `C_DOUBLE`.
!
! Examples
!
! - [test 1](|base|CInterface/examples/optval_c_double_test_1.F90)
!
! See also: [[optval_c_double_1]], [[optval_c_double_2]]

INTERFACE optval_c_double
  MODULE PROCEDURE optval_c_double_1, optval_c_double_2
END INTERFACE optval_c_double

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy `n` bytes from `src` to `dest` (C `memcpy`).
!
! This binds to the C function `memcpy`.
! It copies `n` bytes from the memory at `src` to the memory at `dest`.
! It returns `dest`.
!
! @warning
! The two memory ranges must not overlap.
! Use [[C_Memmove]] when they can overlap.
! @endwarning
!
! The C prototype is:
!
!```c
! void *memcpy(void *dest, const void *src, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Memcpy_test_1.F90)
!
! See also: [[C_Memmove]]

INTERFACE
  FUNCTION C_MEMCPY(dest, src, n) RESULT(RESULT) BIND(C, name="memcpy")
    IMPORT C_void_ptr, C_SIZE_T
    TYPE(C_VOID_PTR) :: RESULT
    !! the pointer `dest`
    TYPE(C_VOID_PTR), VALUE, INTENT(IN) :: dest
    !! destination memory, written by the call, at least `n` bytes
    TYPE(C_VOID_PTR), VALUE, INTENT(IN) :: src
    !! source memory, read only, at least `n` bytes
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: n
    !! number of bytes to copy
  END FUNCTION C_MEMCPY
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: Copy `n` bytes from `src` to `dest`, overlap allowed (C `memmove`).
!
! This binds to the C function `memmove`.
! It copies `n` bytes from the memory at `src` to the memory at `dest`.
! It returns `dest`.
!
! The result is correct even when the two ranges overlap.
!
! The C prototype is:
!
!```c
! void *memmove(void *dest, const void *src, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Memmove_test_1.F90)
!
! See also: [[C_Memcpy]]

INTERFACE
  FUNCTION C_memmove(dest, src, n) RESULT(RESULT) BIND(C, name="memmove")
    IMPORT C_void_ptr, C_SIZE_T
    TYPE(C_void_ptr) :: RESULT
    !! the pointer `dest`
    TYPE(C_void_ptr), VALUE, INTENT(IN) :: dest
    !! destination memory, written by the call, at least `n` bytes
    TYPE(C_void_ptr), VALUE, INTENT(IN) :: src
    !! source memory, read only, at least `n` bytes
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: n
    !! number of bytes to copy
  END FUNCTION C_memmove
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Set `n` bytes of `s` to the value `c` (C `memset`).
!
! This binds to the C function `memset`.
! It writes the byte value `c` into the first `n` bytes at `s`.
! It returns `s`.
!
! The C prototype is:
!
!```c
! void *memset(void *s, int c, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Memset_test_1.F90)

INTERFACE
  FUNCTION C_memset(s, c, n) RESULT(RESULT) BIND(C, name="memset")
    IMPORT :: C_void_ptr, C_INT, C_SIZE_T
    TYPE(C_void_ptr) :: RESULT
    !! the pointer `s`
    TYPE(C_void_ptr), VALUE, INTENT(in) :: s
    !! memory to fill, written by the call, at least `n` bytes
    INTEGER(C_INT), VALUE, INTENT(in) :: c
    !! byte value to write; C converts it to an unsigned char
    INTEGER(C_SIZE_T), VALUE, INTENT(in) :: n
    !! number of bytes to set
  END FUNCTION C_memset
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Compare `n` bytes of `s1` and `s2` (C `memcmp`).
!
! This binds to the C function `memcmp`.
! It compares the first `n` bytes at `s1` and `s2`, byte by byte.
!
! The result is zero if all `n` bytes are equal.
! It is negative if the first differing byte of `s1` is smaller.
! It is positive if that byte of `s1` is larger.
!
! The C prototype is:
!
!```c
! int memcmp(const void *s1, const void *s2, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Memcmp_test_1.F90)

INTERFACE
  PURE FUNCTION C_memcmp(s1, s2, n) RESULT(RESULT) BIND(C, name="memcmp")
    IMPORT :: C_INT, C_void_ptr, C_SIZE_T
    INTEGER(C_INT) :: RESULT
    !! zero, negative or positive, as described above
    TYPE(C_void_ptr), VALUE, INTENT(IN) :: s1
    !! first memory block, at least `n` bytes
    TYPE(C_void_ptr), VALUE, INTENT(IN) :: s2
    !! second memory block, at least `n` bytes
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: n
    !! number of bytes to compare
  END FUNCTION C_memcmp
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Search the first `n` bytes of `s` for the value `c` (C `memchr`).
!
! This binds to the C function `memchr`.
! It returns a pointer to the first byte equal to `c`.
! It returns a null pointer if no byte matches.
! Test the result with `C_ASSOCIATED`.
!
! The C prototype is:
!
!```c
! void *memchr(const void *s, int c, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Memchr_test_1.F90)

INTERFACE
  PURE FUNCTION C_memchr(s, c, n) RESULT(RESULT) BIND(C, name="memchr")
    IMPORT :: C_void_ptr, C_INT, C_SIZE_T
    TYPE(C_void_ptr) :: RESULT
    !! pointer to the first match, or a null pointer
    TYPE(C_void_ptr), VALUE, INTENT(IN) :: s
    !! memory to search, at least `n` bytes
    INTEGER(C_INT), VALUE, INTENT(IN) :: c
    !! byte value to look for; C converts it to an unsigned char
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: n
    !! number of bytes to search
  END FUNCTION C_memchr
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy the C string `src` to `dest` (C `strcpy`).
!
! This binds to the C function `strcpy`.
! It copies the string at `src`, including its end mark `NUL`, to `dest`.
! It returns `dest`.
!
! @warning
! `dest` must have room for the whole string and its `NUL`.
! The call does not check this.
! Use [[C_Strncpy]] to limit the number of copied characters.
! @endwarning
!
! The C prototype is:
!
!```c
! char *strcpy(char *dest, const char *src);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strcpy_test_1.F90)
!
! See also: [[C_Strncpy]]

INTERFACE
  FUNCTION C_strcpy(dest, src) RESULT(RESULT) BIND(C, name="strcpy")
    IMPORT :: C_CHAR_PTR
    TYPE(C_CHAR_PTR) :: RESULT
    !! the pointer `dest`
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: dest
    !! destination buffer, written by the call
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: src
    !! source string, ended by `NUL`
  END FUNCTION C_strcpy
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy at most `n` characters of `src` to `dest` (C `strncpy`).
!
! This binds to the C function `strncpy`.
! It copies at most `n` characters of the string at `src` to `dest`.
! It returns `dest`.
!
! If `src` is shorter than `n`, C pads `dest` with `NUL` up to `n`.
!
! @warning
! If `src` has `n` or more characters, `dest` gets no `NUL`.
! Add the end mark yourself in that case.
! @endwarning
!
! The C prototype is:
!
!```c
! char *strncpy(char *dest, const char *src, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strncpy_test_1.F90)
!
! See also: [[C_Strcpy]]

INTERFACE
  FUNCTION C_strncpy(dest, src, n) RESULT(RESULT) BIND(C, name="strncpy")
    IMPORT C_CHAR_PTR, C_SIZE_T
    TYPE(C_CHAR_PTR) :: RESULT
    !! the pointer `dest`
    TYPE(C_CHAR_PTR), VALUE, INTENT(in) :: dest
    !! destination buffer, written by the call, at least `n` characters
    TYPE(C_CHAR_PTR), VALUE, INTENT(in) :: src
    !! source string
    INTEGER(C_SIZE_T), VALUE, INTENT(in) :: n
    !! maximum number of characters to copy
  END FUNCTION C_strncpy
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Append the C string `src` to the end of `dest` (C `strcat`).
!
! This binds to the C function `strcat`.
! It copies the string at `src` over the `NUL` that ends `dest`.
! It adds a new `NUL` at the end.
! It returns `dest`.
!
! @warning
! `dest` must be a `NUL`-ended string with room for both strings.
! The call does not check this.
! Use [[C_Strncat]] to limit the number of appended characters.
! @endwarning
!
! The C prototype is:
!
!```c
! char *strcat(char *dest, const char *src);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strcat_test_1.F90)
!
! See also: [[C_Strncat]]

INTERFACE
  FUNCTION C_strcat(dest, src) RESULT(RESULT) BIND(C, name="strcat")
    IMPORT :: C_CHAR_PTR
    TYPE(C_CHAR_PTR) :: RESULT
    !! the pointer `dest`
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: dest
    !! string to extend, written by the call
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: src
    !! string to append, ended by `NUL`
  END FUNCTION C_strcat
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Append at most `n` characters of `src` to `dest` (C `strncat`).
!
! This binds to the C function `strncat`.
! It appends at most `n` characters of the string at `src` to `dest`.
! It always adds a `NUL` at the end.
! It returns `dest`.
!
! @warning
! `dest` must be a `NUL`-ended string with room for the appended
! characters and the new `NUL`.
! The call does not check this.
! @endwarning
!
! The C prototype is:
!
!```c
! char *strncat(char *dest, const char *src, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strncat_test_1.F90)
!
! See also: [[C_Strcat]]

INTERFACE
  FUNCTION C_strncat(dest, src, n) RESULT(RESULT) BIND(C, name="strncat")
    IMPORT :: C_CHAR_PTR, C_SIZE_T
    TYPE(C_CHAR_PTR) :: RESULT
    !! the pointer `dest`
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: dest
    !! string to extend, written by the call
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: src
    !! string to append
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: n
    !! maximum number of characters to append
  END FUNCTION C_strncat
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Compare the C strings `s1` and `s2` (C `strcmp`).
!
! This binds to the C function `strcmp`.
! It compares the two strings character by character.
!
! The result is zero if the strings are equal.
! It is negative if `s1` sorts before `s2`.
! It is positive if `s1` sorts after `s2`.
!
! The C prototype is:
!
!```c
! int strcmp(const char *s1, const char *s2);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strcmp_test_1.F90)
!
! See also: [[C_Strncmp]]

INTERFACE
  PURE FUNCTION C_strcmp(s1, s2) RESULT(RESULT) BIND(C, name="strcmp")
    IMPORT :: C_INT, C_CHAR_PTR
    INTEGER(C_INT) :: RESULT
    !! zero, negative or positive, as described above
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: s1
    !! first string, ended by `NUL`
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: s2
    !! second string, ended by `NUL`
  END FUNCTION C_strcmp
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Compare at most `n` characters of `s1` and `s2` (C `strncmp`).
!
! This binds to the C function `strncmp`.
! It compares the strings character by character.
! It stops after `n` characters or at the first `NUL`.
!
! The result is zero if the compared parts are equal.
! It is negative if `s1` sorts before `s2`.
! It is positive if `s1` sorts after `s2`.
!
! The C prototype is:
!
!```c
! int strncmp(const char *s1, const char *s2, size_t n);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strncmp_test_1.F90)
!
! See also: [[C_Strcmp]]

INTERFACE
  PURE FUNCTION C_strncmp(s1, s2, n) RESULT(RESULT) BIND(C, name="strncmp")
    IMPORT :: C_INT, C_CHAR_PTR, C_SIZE_T
    INTEGER(C_INT) :: RESULT
    !! zero, negative or positive, as described above
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: s1
    !! first string
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: s2
    !! second string
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: n
    !! maximum number of characters to compare
  END FUNCTION C_strncmp
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Return the length of the C string `s` (C `strlen`).
!
! This binds to the C function `strlen`.
! It counts the characters before the first `NUL`.
! The `NUL` itself is not counted.
!
! @warning
! `s` must end with `NUL` and must not be a null pointer.
! Otherwise the call can crash.
! @endwarning
!
! The C prototype is:
!
!```c
! size_t strlen(const char *s);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strlen_test_1.F90)
!
! See also: [[C_Strlen_Safe]]

INTERFACE
  PURE FUNCTION C_strlen(s) RESULT(RESULT) BIND(C, name="strlen")
    IMPORT :: C_CHAR_PTR, C_SIZE_T
    INTEGER(C_SIZE_T) :: RESULT
    !! number of characters before `NUL`
    TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: s
    !! string, ended by `NUL`
  END FUNCTION C_strlen
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Allocate a block of zeroed C memory (C `calloc`).
!
! This binds to the C function `calloc`.
! It returns a pointer to a block of `nmemb * size` bytes.
! It sets all bytes of the block to zero.
! It returns a null pointer if the allocation fails.
!
! @note
! Release the block with [[C_Free]].
! @endnote
!
! The C prototype is:
!
!```c
! void *calloc(size_t nmemb, size_t size);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Calloc_test_1.F90)
!
! See also: [[C_Malloc]], [[C_Realloc]], [[C_Free]]

INTERFACE
  TYPE(C_void_ptr) FUNCTION C_calloc(nmemb, size) BIND(C, name="calloc")
    IMPORT :: C_void_ptr, C_SIZE_T
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: nmemb, size
    !! `nmemb` is the number of elements, `size` is the size of one
    !! element in bytes
  END FUNCTION C_calloc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Allocate a block of C memory (C `malloc`).
!
! This binds to the C function `malloc`.
! It returns a pointer to a block of `size` bytes.
! The content of the block stays undefined.
! It returns a null pointer if the allocation fails.
!
! @note
! Release the block with [[C_Free]].
! @endnote
!
! The C prototype is:
!
!```c
! void *malloc(size_t size);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Malloc_test_1.F90)
!
! See also: [[C_Calloc]], [[C_Realloc]], [[C_Free]]

INTERFACE
  TYPE(C_void_ptr) FUNCTION C_malloc(size) BIND(C, name="malloc")
    IMPORT :: C_void_ptr, C_SIZE_T
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: size
    !! number of bytes to allocate
  END FUNCTION C_malloc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Release a block of C memory (C `free`).
!
! This binds to the C function `free`.
! It releases the block at `ptr`.
!
! @warning
! Do not use `ptr` after the call. Do not free the same block twice.
! @endwarning
!
! The C prototype is:
!
!```c
! void free(void *ptr);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Free_test_1.F90)
!
! See also: [[C_Malloc]], [[C_Calloc]], [[C_Realloc]]

INTERFACE
  SUBROUTINE C_free(ptr) BIND(C, name="free")
    IMPORT :: C_void_ptr
    TYPE(C_void_ptr), VALUE, INTENT(IN) :: ptr
    !! block to release, from `C_Malloc`, `C_Calloc` or `C_Realloc`
  END SUBROUTINE C_free
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Change the size of a block of C memory (C `realloc`).
!
! This binds to the C function `realloc`.
! It resizes the block at `ptr` to `size` bytes.
! It keeps the content up to the smaller of the old and new sizes.
! The block may move, so use the returned pointer from now on.
! It returns a null pointer if the allocation fails.
!
! @warning
! Do not use `ptr` after a successful call. Free the returned pointer
! with [[C_Free]]. After a failed call the old block is still valid.
! @endwarning
!
! The C prototype is:
!
!```c
! void *realloc(void *ptr, size_t size);
!```
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Realloc_test_1.F90)
!
! See also: [[C_Malloc]], [[C_Calloc]], [[C_Free]]

INTERFACE
  TYPE(C_void_ptr) FUNCTION C_realloc(ptr, size) BIND(C, name="realloc")
    IMPORT :: C_void_ptr, C_SIZE_T
    TYPE(C_void_ptr), VALUE, INTENT(IN) :: ptr
    !! block to resize, from `C_Malloc`, `C_Calloc` or `C_Realloc`
    INTEGER(C_SIZE_T), VALUE, INTENT(IN) :: size
    !! new size in bytes
  END FUNCTION C_realloc
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Check whether a C pointer is not null, in a pure function.
!
! Returns `.TRUE.` if `ptr` is not a null pointer.
! It does the same as the Fortran intrinsic `C_ASSOCIATED`.
! Unlike the intrinsic, it works inside `PURE` procedures.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `ptr` is not null
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Associated_Pure_test_1.F90)

PURE FUNCTION C_ASSOCIATED_PURE(ptr) RESULT(ans)
  TYPE(C_PTR), INTENT(IN) :: ptr
  !! C pointer to check
  LOGICAL(LGT) :: ans
  !! `.TRUE.` if `ptr` is not null

  ! internal variables
  INTEGER(C_INTPTR_T) :: iptr

  iptr = TRANSFER(ptr, iptr)
  ans = (iptr .NE. 0)
END FUNCTION C_ASSOCIATED_PURE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C string, given by a pointer, to a Fortran string.
!
! Copies the characters that `C_string` points to into `F_string`.
! The copy stops at the first `NUL` character or when `F_string` is full.
! It fills the rest of `F_string` with blanks.
!
! If `C_string` is a null pointer, `F_string` becomes blank.
!
! You can call it as `C_F_String(F_string, C_string)` or as an
! assignment `F_string = C_string`.
!
! @note
! `C_string` must end with `NUL`, or be at least `LEN(F_string)` long.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_F_String_test_1.F90)
! - [test 2](|base|CInterface/examples/C_F_String_test_2.F90)
! - [test 3](|base|CInterface/examples/C_F_String_test_3.F90)
! - [test 4](|base|CInterface/examples/C_F_String_test_4.F90)
! - [test 1](|base|CInterface/examples/Assignment_test_1.F90)
!   with the assignment form
!
! See also: [[C_F_String_Chars]]

SUBROUTINE F_String_Assign_C_String(F_string, C_string)
  CHARACTER(*), INTENT(OUT) :: F_string
  !! Fortran string that receives the copy
  TYPE(C_CHAR_PTR), INTENT(IN) :: C_string
  !! pointer to the C string, ended by `NUL`

  ! internal variables
  CHARACTER(1, KIND=C_CHAR), POINTER :: p_chars(:)
  INTEGER(I4B) :: i
  LOGICAL(LGT) :: isok

  isok = C_ASSOCIATED(C_string)
  IF (.NOT. isok) THEN
    F_string = ''
  ELSE

    CALL C_F_POINTER(C_string, p_chars, [HUGE(0)])
    DO i = 1, LEN(F_string)
      IF (p_chars(i) .EQ. NUL) EXIT
      F_string(i:i) = p_chars(i)
    END DO

    IF (i .LE. LEN(F_string)) F_string(i:) = ' '
  END IF
END SUBROUTINE F_String_Assign_C_String

!----------------------------------------------------------------------------
!                                                            C_F_String_Chars
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: Copy a C string held in a character array to a Fortran string.
!
! Copies the characters of `C_string` to `F_string`.
! The copy stops at the first `NUL` character, at the end of
! `C_string`, or when `F_string` is full.
! It fills the rest of `F_string` with blanks.
! `C_string` does not need a `NUL` at the end.
!
! Call it through the generic name [[C_F_String]] as
! `CALL C_F_String(F_string, C_string)`. The output comes first, as in
! [[F_String_Assign_C_String]].
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_F_String_test_1.F90)
! - [test 2](|base|CInterface/examples/C_F_String_test_2.F90)
! - [test 3](|base|CInterface/examples/C_F_String_test_3.F90)
! - [test 4](|base|CInterface/examples/C_F_String_test_4.F90)
! - [test 5](|base|CInterface/examples/C_F_String_test_5.F90)
!
! See also: [[F_String_Assign_C_String]]

SUBROUTINE C_F_String_Chars(F_string, C_string)
  CHARACTER(*), INTENT(OUT) :: F_string
  !! Fortran string that receives the copy, its length is `LEN(F_string)`
  CHARACTER(1, KIND=C_CHAR), INTENT(IN) :: C_string(:)
  !! C string as an array of single characters, `NUL` at the end optional

  ! internal variable
  INTEGER(I4B) :: i

  DO i = 1, MIN(LEN(F_string), SIZE(C_string))
    IF (C_string(i) .EQ. NUL) EXIT
    F_string(i:i) = C_string(i)
  END DO
  IF (i .LE. LEN(F_string)) F_string(i:) = ' '
END SUBROUTINE C_F_String_Chars

!----------------------------------------------------------------------------
!                                                                    Fstring
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: Convert a C string in a character array to a Fortran string.
!
! Returns the characters of `C_string` before the first `NUL`.
! If there is no `NUL`, it returns all characters of the array.
! The result has exactly that length.
!
! Call it through the generic name [[FString]].
!
! Examples
!
! - [test 1](|base|CInterface/examples/FString_test_1.F90)
!
! See also: [[C_F_String]]

FUNCTION FString1(C_string) RESULT(ans)
  CHARACTER(1, KIND=C_CHAR), INTENT(IN) :: C_string(:)
  !! C string as an array of single characters
  CHARACTER(:), ALLOCATABLE :: ans
  !! Fortran string without the final `NUL`

  ! internal variables
  INTEGER(I4B) :: i, n, m
  LOGICAL(LGT) :: isok

  n = SIZE(C_string)
  m = 0
  count_loop: DO i = 1, n
    isok = C_string(i) .EQ. NUL

    IF (isok) THEN
      EXIT count_loop
    ELSE
      m = m + 1
    END IF
  END DO count_loop

  ALLOCATE (CHARACTER(m) :: ans)
  DO i = 1, m
    ans(i:i) = C_string(i)
  END DO
END FUNCTION FString1

!----------------------------------------------------------------------------
!                                                                    Fstring
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: Convert a C string in a scalar character string to Fortran.
!
! Returns the characters of `C_string` before the first `NUL`.
! If there is no `NUL`, it returns all of `C_string`.
! The result has exactly that length.
!
! Use it for the result of [[CString]]: `FString(CString(x))`.
!
! Call it through the generic name [[FString]].
!
! Examples
!
! - [test 2](|base|CInterface/examples/FString_test_2.F90)
!
! See also: [[FString1]], [[CString]]

FUNCTION FString2(C_string) RESULT(ans)
  CHARACTER(*, KIND=C_CHAR), INTENT(IN) :: C_string
  !! C string as a scalar character string, `NUL` at the end optional
  CHARACTER(:), ALLOCATABLE :: ans
  !! Fortran string without the final `NUL`

  ! internal variables
  INTEGER(I4B) :: m

  m = INDEX(C_string, NUL) - 1
  IF (m .LT. 0) m = LEN(C_string)
  ans = C_string(1:m)
END FUNCTION FString2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a Fortran string to memory that a C pointer points to.
!
! Copies `F_string` into the memory at `C_string` and ends it with
! `NUL`. The routine does not allocate memory.
!
! If `C_string_len` is present, the routine copies at most
! `C_string_len - 1` characters and cuts a longer `F_string`.
! If `C_string_len` is zero or negative, it copies nothing.
!
! If `C_string` is a null pointer, it copies nothing.
!
! Call it through the generic name [[F_C_String]].
!
! @note
! Without `C_string_len`, the memory must hold `LEN(F_string) + 1`
! characters.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/F_C_String_test_1.F90)
!
! See also: [[F_C_String_Chars]], [[F_C_String_Dup]]

SUBROUTINE F_C_STRING_PTR(F_string, C_string, C_string_len)
  CHARACTER(*), INTENT(IN) :: F_string
  !! Fortran string to copy
  TYPE(C_CHAR_PTR), INTENT(IN) :: C_string
  !! pointer to the memory that receives the C string
  INTEGER(I4B), INTENT(IN), OPTIONAL :: C_string_len
  !! size of the memory, including the final `NUL`
  ! internal variables
  CHARACTER(1, KIND=C_CHAR), DIMENSION(:), POINTER :: p_chars
  INTEGER(I4B) :: i, strlen
  ! main
  strlen = LEN(F_string)
  IF (PRESENT(C_string_len)) THEN
    IF (C_string_len .LE. 0) RETURN
    strlen = MIN(strlen, C_string_len - 1)
  END IF
  IF (.NOT. C_ASSOCIATED(C_string)) RETURN
  CALL C_F_POINTER(C_string, p_chars, [strlen + 1])
  DO CONCURRENT(i=1:strlen)
    p_chars(i) = F_string(i:i)
  END DO
  p_chars(strlen + 1) = NUL
END SUBROUTINE F_C_STRING_PTR

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a Fortran string to a C string held in a character array.
!
! Copies `F_string` into the array `C_string` and ends it with `NUL`.
!
! If `C_string_len` is present, the routine copies at most
! `C_string_len - 1` characters and cuts a longer `F_string`.
! If `C_string_len` is zero or negative, it copies nothing.
!
! Call it through the generic name [[F_C_String]].
!
! @note
! Without `C_string_len`, `C_string` must hold `LEN(F_string) + 1`
! characters.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/F_C_String_test_1.F90)
!
! See also: [[F_C_String_Ptr]]

SUBROUTINE F_C_STRING_CHARS(F_string, C_string, C_string_len)
  CHARACTER(*), INTENT(IN) :: F_string
  !! Fortran string to copy
  CHARACTER(1, KIND=C_CHAR), INTENT(OUT) :: C_string(*)
  !! receives the C string, including the final `NUL`
  INTEGER(I4B), INTENT(IN), OPTIONAL :: C_string_len
  !! size of `C_string`, including the final `NUL`

  ! internal variables
  INTEGER(I4B) :: i, strlen

  strlen = LEN(F_string)
  IF (PRESENT(C_string_len)) THEN
    IF (C_string_len .LE. 0) RETURN
    strlen = MIN(strlen, C_string_len - 1)
  END IF

  DO CONCURRENT(i=1:strlen)
    C_string(i) = F_string(i:i)
  END DO

  C_string(strlen + 1) = NUL
END SUBROUTINE F_C_STRING_CHARS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-01-21
! summary: Convert a Fortran string to a C string.
!
! Returns `o` without trailing blanks, followed by `C_NULL_CHAR`.
! Use the result as an argument of a C function that expects a
! `const char *`.
!
! Examples
!
! - [test 1](|base|CInterface/examples/CString_test_1.F90)
!
! See also: [[F_C_String]]

FUNCTION CString(o) RESULT(v)
  CHARACTER(*), INTENT(in) :: o
  !! Fortran string
  CHARACTER(:, kind=C_CHAR), ALLOCATABLE :: v
  !! `TRIM(o)` followed by `C_NULL_CHAR`
  v = TRIM(o)//C_NULL_CHAR
END FUNCTION CString

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a Fortran string to new C memory and return the pointer.
!
! Allocates C memory with `C_Malloc`, copies `F_string` into it and
! ends it with `NUL`. It returns a pointer to the new C string.
!
! If `length` is present, it gives the number of characters to copy.
! Otherwise it copies the whole string `F_string`.
! If `length` is larger than `LEN(F_string)`, it copies the whole
! string `F_string`.
!
! If the number of characters is zero or negative, the result is an
! empty C string: one byte that holds `NUL`.
! This is the same as C `strdup("")`.
! The result is a null pointer only if the allocation fails.
!
! @note
! The caller owns the memory. Release it with [[C_String_Free]].
! @endnote
!
! Returns:
!   `C_string` : `TYPE(C_PTR)` - pointer to the new C string, or null
!
! Examples
!
! - [test 1](|base|CInterface/examples/F_C_String_Dup_test_1.F90)
! - [test 2](|base|CInterface/examples/F_C_String_Dup_test_2.F90)
! - [test 3](|base|CInterface/examples/F_C_String_Dup_test_3.F90)
!   with an empty string and a zero or negative length
!
! See also: [[F_C_String]], [[C_String_Free]]

FUNCTION F_C_STRING_DUP(F_string, length) RESULT(C_string)
  CHARACTER(*), INTENT(IN) :: F_string
  !! Fortran string to copy
  INTEGER(I4B), INTENT(IN), OPTIONAL :: length
  !! number of characters to copy, default `LEN(F_string)`;
  !! a value above `LEN(F_string)` is reduced to `LEN(F_string)`
  TYPE(C_PTR) :: C_string
  !! pointer to the new C string, null on failure
  ! internal variables
  CHARACTER(1, KIND=C_CHAR), POINTER :: C_string_ptr(:)
  INTEGER(I4B) :: i
  INTEGER(C_SIZE_T) :: strlen
  ! main
  IF (PRESENT(length)) THEN
    strlen = MIN(INT(length, C_SIZE_T), LEN(F_string, KIND=C_SIZE_T))
  ELSE
    strlen = LEN(F_string)
  END IF
  strlen = MAX(strlen, 0_C_SIZE_T)
  C_string = C_MALLOC(strlen + 1)
  IF (C_ASSOCIATED(C_string)) THEN
    CALL C_F_POINTER(C_string, C_string_ptr, [strlen + 1])
    DO CONCURRENT(i=1:strlen)
      C_string_ptr(i) = F_string(i:i)
    END DO
    C_string_ptr(strlen + 1) = NUL
  END IF
END FUNCTION F_C_STRING_DUP

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Return the length of a C string, or 0 for a null pointer.
!
! Returns the number of characters before the final `NUL` of `s`.
! If `s` is a null pointer, it returns 0.
! This differs from `C_Strlen`, which needs a valid pointer.
!
! Returns:
!   length : `INTEGER(C_SIZE_T)` - length of the C string, 0 if null
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Strlen_Safe_test_1.F90)
!
! See also: [[C_Strlen]], [[C_String_Value]]

PURE FUNCTION C_STRLEN_SAFE(s) RESULT(length)
  INTEGER(C_SIZE_T) :: length
  !! length of the C string, without the final `NUL`
  TYPE(C_CHAR_PTR), VALUE, INTENT(IN) :: s
  !! pointer to a C string, ended by `NUL`
  !
  IF (.NOT. C_ASSOCIATED_PURE(s)) THEN
    length = 0
  ELSE
    length = C_STRLEN(s)
  END IF
END FUNCTION C_STRLEN_SAFE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Return the text of a C string as a Fortran string.
!
! Returns a copy of the characters that `C_string` points to.
! The result has the length of the C string, without the final `NUL`.
! If `C_string` is a null pointer, the result is an empty string.
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_String_Value_test_1.F90)
!
! See also: [[C_Strlen_Safe]]

FUNCTION C_STRING_VALUE(C_string) RESULT(F_string)
  TYPE(C_CHAR_PTR), INTENT(IN) :: C_string
  !! pointer to a C string, ended by `NUL`
  CHARACTER(LEN=C_STRLEN_SAFE(C_string)) :: F_string
  !! copy of the C string
  ! internal variables
  CHARACTER(1, kind=C_CHAR), DIMENSION(:), POINTER :: p_chars
  INTEGER(I4B) :: i, length
  ! main
  length = LEN(F_string)
  IF (length .NE. 0) THEN
    CALL C_F_POINTER(C_string, p_chars, [length])
    DO CONCURRENT(i=1:length)
      F_string(i:i) = p_chars(i)
    END DO
  END IF
END FUNCTION C_STRING_VALUE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-17
! summary: Allocate C memory for a string of given length.
!
! Allocates `length + 1` bytes of C memory with `C_Malloc`.
! The extra byte holds the final `NUL`.
! The routine writes `NUL` into the first byte only.
! The other bytes are not initialized.
!
! The result is a null pointer if the allocation fails.
!
! @note
! The caller owns the memory. Release it with [[C_String_Free]].
! @endnote
!
! Returns:
!   `C_string` : `TYPE(C_PTR)` - pointer to the new memory, or null
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_String_Alloc_test_1.F90)
!
! See also: [[C_String_Free]], [[F_C_String_Dup]]

FUNCTION C_STRING_ALLOC(length) RESULT(C_string)
  INTEGER(C_SIZE_T), INTENT(IN) :: length
  !! number of characters, without the final `NUL`
  TYPE(C_PTR) :: C_String
  !! pointer to the new memory, null on failure

  ! internal variables
  CHARACTER(1, KIND=C_CHAR), POINTER :: C_CHARPTR

  C_string = C_MALLOC(length + 1)
  IF (C_ASSOCIATED(C_string)) THEN
    CALL C_F_POINTER(C_string, C_charptr)
    C_CHARPTR = NUL
  END IF
END FUNCTION C_STRING_ALLOC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Release C memory and reset the pointer to null.
!
! Frees the memory that `ptr` points to, then sets `ptr` to null.
! If `ptr` is already null, it does nothing.
! This makes a second call with the same `ptr` safe.
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_String_Free_test_1.F90)
!
! See also: [[C_String_Alloc]], [[F_C_String_Dup]]

SUBROUTINE C_STRING_FREE(ptr)
  TYPE(C_PTR), INTENT(INOUT) :: ptr
  !! pointer to the memory to free, null on return

  IF (C_ASSOCIATED(ptr)) THEN
    CALL C_FREE(ptr)
    ptr = C_NULL_PTR
  END IF
END SUBROUTINE C_STRING_FREE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of `INT8` values into a Fortran vector.
!
! Copies `SIZE(vec)` values from the C array at `cptr` into `vec`.
! If `cptr` is null, it sets `vec` to zero.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! @note
! The C array must hold at least `SIZE(vec)` values of type `INT8`.
! @endnote
!
! See also: [[C_Ptr_To_Int_Vec]]

SUBROUTINE C_PTR_TO_Int8_VEC(vec, cptr)
  INTEGER(INT8), INTENT(OUT) :: vec(:)
  !! output vector, set to zero if `cptr` is null
  TYPE(C_PTR), INTENT(IN) :: cptr
  !! C pointer to an array of at least `SIZE(vec)` values
  ! Internal variables
  INTEGER(I4B) :: n, ii
  INTEGER(INT8), POINTER :: p(:)
  ! main
  n = SIZE(vec)
  vec = 0
  IF (C_ASSOCIATED(cptr)) THEN
    CALL C_F_POINTER(cptr, p, [n])
    DO ii = 1, n
      vec(ii) = p(ii)
    END DO
  END IF
END SUBROUTINE C_PTR_TO_Int8_VEC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of `INT16` values into a Fortran vector.
!
! Copies `SIZE(vec)` values from the C array at `cptr` into `vec`.
! If `cptr` is null, it sets `vec` to zero.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! @note
! The C array must hold at least `SIZE(vec)` values of type `INT16`.
! @endnote
!
! See also: [[C_Ptr_To_Int8_Vec]], [[C_Ptr_To_Int_Vec]]

SUBROUTINE C_PTR_TO_Int16_VEC(vec, cptr)
  INTEGER(INT16), INTENT(OUT) :: vec(:)
  !! output vector, set to zero if `cptr` is null
  TYPE(C_PTR), INTENT(IN) :: cptr
  !! C pointer to an array of at least `SIZE(vec)` values
  ! Internal variables
  INTEGER(I4B) :: n, ii
  INTEGER(INT16), POINTER :: p(:)
  ! main
  n = SIZE(vec)
  vec = 0
  IF (C_ASSOCIATED(cptr)) THEN
    CALL C_F_POINTER(cptr, p, [n])
    DO ii = 1, n
      vec(ii) = p(ii)
    END DO
  END IF
END SUBROUTINE C_PTR_TO_Int16_VEC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of `INT32` values into a Fortran vector.
!
! Copies `SIZE(vec)` values from the C array at `cptr` into `vec`.
! If `cptr` is null, it sets `vec` to zero.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! @note
! The C array must hold at least `SIZE(vec)` values of type `INT32`.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Ptr_To_Int_Vec_test_1.F90)
! - [test 2](|base|CInterface/examples/C_Ptr_To_Int_Vec_test_2.F90)
!
! See also: [[C_Ptr_To_Int8_Vec]], [[C_Ptr_To_Int_Vec]]

SUBROUTINE C_PTR_TO_Int32_VEC(vec, cptr)
  INTEGER(INT32), INTENT(OUT) :: vec(:)
  !! output vector, set to zero if `cptr` is null
  TYPE(C_PTR), INTENT(IN) :: cptr
  !! C pointer to an array of at least `SIZE(vec)` values
  ! Internal variables
  INTEGER(I4B) :: n, ii
  INTEGER(INT32), POINTER :: p(:)
  ! main
  n = SIZE(vec)
  vec = 0
  IF (C_ASSOCIATED(cptr)) THEN
    CALL C_F_POINTER(cptr, p, [n])
    DO ii = 1, n
      vec(ii) = p(ii)
    END DO
  END IF
END SUBROUTINE C_PTR_TO_Int32_VEC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of `INT64` values into a Fortran vector.
!
! Copies `SIZE(vec)` values from the C array at `cptr` into `vec`.
! If `cptr` is null, it sets `vec` to zero.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! @note
! The C array must hold at least `SIZE(vec)` values of type `INT64`.
! @endnote
!
! See also: [[C_Ptr_To_Int8_Vec]], [[C_Ptr_To_Int_Vec]]

SUBROUTINE C_PTR_TO_Int64_VEC(vec, cptr)
  INTEGER(INT64), INTENT(OUT) :: vec(:)
  !! output vector, set to zero if `cptr` is null
  TYPE(C_PTR), INTENT(IN) :: cptr
  !! C pointer to an array of at least `SIZE(vec)` values
  ! Internal variables
  INTEGER(I4B) :: n, ii
  INTEGER(INT64), POINTER :: p(:)
  ! main
  n = SIZE(vec)
  vec = 0
  IF (C_ASSOCIATED(cptr)) THEN
    CALL C_F_POINTER(cptr, p, [n])
    DO ii = 1, n
      vec(ii) = p(ii)
    END DO
  END IF
END SUBROUTINE C_PTR_TO_Int64_VEC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of `REAL32` values into a Fortran vector.
!
! Copies `SIZE(vec)` values from the C array at `cptr` into `vec`.
! If `cptr` is null, it sets `vec` to zero.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! @note
! The C array must hold at least `SIZE(vec)` values of type `REAL32`.
! @endnote
!
! See also: [[C_Ptr_To_Real_Vec]]

SUBROUTINE C_PTR_TO_Real32_VEC(vec, cptr)
  REAL(REAL32), INTENT(OUT) :: vec(:)
  !! output vector, set to zero if `cptr` is null
  TYPE(C_PTR), INTENT(IN) :: cptr
  !! C pointer to an array of at least `SIZE(vec)` values
  ! Internal variables
  INTEGER :: n, ii
  REAL(REAL32), POINTER :: p(:)
  ! main
  n = SIZE(vec)
  vec = 0
  IF (C_ASSOCIATED(cptr)) THEN
    CALL C_F_POINTER(cptr, p, [n])
    DO ii = 1, n
      vec(ii) = p(ii)
    END DO
  END IF
END SUBROUTINE C_PTR_TO_Real32_VEC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-23
! summary: Copy a C array of `REAL64` values into a Fortran vector.
!
! Copies `SIZE(vec)` values from the C array at `cptr` into `vec`.
! If `cptr` is null, it sets `vec` to zero.
!
! @note
! The routine does not free the memory behind `cptr`.
! The caller owns this memory and frees it, for example with `C_Free`.
! @endnote
!
! @note
! The C array must hold at least `SIZE(vec)` values of type `REAL64`.
! @endnote
!
! Examples
!
! - [test 1](|base|CInterface/examples/C_Ptr_To_Real_Vec_test_1.F90)
! - [test 2](|base|CInterface/examples/C_Ptr_To_Real_Vec_test_2.F90)
!
! See also: [[C_Ptr_To_Real32_Vec]], [[C_Ptr_To_Real_Vec]]

SUBROUTINE C_PTR_TO_Real64_VEC(vec, cptr)
  REAL(REAL64), INTENT(OUT) :: vec(:)
  !! output vector, set to zero if `cptr` is null
  TYPE(C_PTR), INTENT(IN) :: cptr
  !! C pointer to an array of at least `SIZE(vec)` values
  ! Internal variables
  INTEGER :: n, ii
  REAL(REAL64), POINTER :: p(:)
  ! main
  n = SIZE(vec)
  vec = 0
  IF (C_ASSOCIATED(cptr)) THEN
    CALL C_F_POINTER(cptr, p, [n])
    DO ii = 1, n
      vec(ii) = p(ii)
    END DO
  END IF
END SUBROUTINE C_PTR_TO_Real64_VEC

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Return an optional `C_INT` value.
!
! Returns `option` if it is present.
! Otherwise it returns `default`.
!
! Call it through the generic name [[optval_c_int]].
!
! See also: [[optval_c_int]]

PURE FUNCTION optval_c_int_1(default, option) RESULT(res)
  INTEGER(C_INT), INTENT(IN) :: default
  !! value to use when `option` is absent
  INTEGER(C_INT), OPTIONAL, INTENT(IN) :: option
  !! optional value, it takes precedence over `default`
  INTEGER(C_INT) :: res
  !! `option` if present, otherwise `default`
  IF (PRESENT(option)) THEN
    res = INT(option, KIND=C_INT)
  ELSE
    res = INT(default, KIND=C_INT)
  END IF
END FUNCTION optval_c_int_1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Return an optional value as `C_SIZE_T`, from `INT32` arguments.
!
! Returns `option` if it is present.
! Otherwise it returns `default`.
! The result has the kind `C_SIZE_T`.
!
! Call it through the generic name [[optval_c_size_t]].
!
! See also: [[optval_c_size_t]], [[optval_c_size_t_2]]

PURE FUNCTION optval_c_size_t_1(default, option) RESULT(res)
  INTEGER(INT32), INTENT(IN) :: default
  !! value to use when `option` is absent
  INTEGER(INT32), OPTIONAL, INTENT(IN) :: option
  !! optional value, it takes precedence over `default`
  INTEGER(C_SIZE_T) :: res
  !! `option` if present, otherwise `default`
  IF (PRESENT(option)) THEN
    res = INT(option, KIND=C_SIZE_T)
  ELSE
    res = INT(default, KIND=C_SIZE_T)
  END IF
END FUNCTION optval_c_size_t_1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Return an optional value as `C_SIZE_T`, from `INT64` arguments.
!
! Returns `option` if it is present.
! Otherwise it returns `default`.
! The result has the kind `C_SIZE_T`.
!
! Call it through the generic name [[optval_c_size_t]].
!
! See also: [[optval_c_size_t]], [[optval_c_size_t_1]]

PURE FUNCTION optval_c_size_t_2(default, option) RESULT(res)
  INTEGER(INT64), INTENT(IN) :: default
  !! value to use when `option` is absent
  INTEGER(INT64), OPTIONAL, INTENT(IN) :: option
  !! optional value, it takes precedence over `default`
  INTEGER(C_SIZE_T) :: res
  !! `option` if present, otherwise `default`
  IF (PRESENT(option)) THEN
    res = INT(option, KIND=C_SIZE_T)
  ELSE
    res = INT(default, KIND=C_SIZE_T)
  END IF
END FUNCTION optval_c_size_t_2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Return an optional `C_DOUBLE` value, with a `REAL32` default.
!
! Returns `option` if it is present.
! Otherwise it returns `default`, converted to `C_DOUBLE`.
!
! Call it through the generic name [[optval_c_double]].
!
! See also: [[optval_c_double]], [[optval_c_double_2]]

PURE FUNCTION optval_c_double_1(default, option) RESULT(res)
  REAL(REAL32), INTENT(in) :: default
  !! value to use when `option` is absent
  REAL(C_DOUBLE), OPTIONAL, INTENT(in) :: option
  !! optional value, it takes precedence over `default`
  REAL(C_DOUBLE) :: res
  !! `option` if present, otherwise `default`
  res = REAL(default, kind=C_DOUBLE)
  IF (PRESENT(option)) res = REAL(option, kind=C_DOUBLE)
END FUNCTION optval_c_double_1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Return an optional `C_DOUBLE` value, with a `REAL64` default.
!
! Returns `option` if it is present.
! Otherwise it returns `default`, converted to `C_DOUBLE`.
!
! Call it through the generic name [[optval_c_double]].
!
! See also: [[optval_c_double]], [[optval_c_double_1]]

PURE FUNCTION optval_c_double_2(default, option) RESULT(res)
  REAL(REAL64), INTENT(IN) :: default
  !! value to use when `option` is absent
  REAL(C_DOUBLE), OPTIONAL, INTENT(in) :: option
  !! optional value, it takes precedence over `default`
  REAL(C_DOUBLE) :: res
  !! `option` if present, otherwise `default`
  res = REAL(default, kind=C_DOUBLE)
  IF (PRESENT(option)) res = REAL(option, kind=C_DOUBLE)
END FUNCTION optval_c_double_2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-11-06
! summary: Return an optional logical value as a C integer.
!
! Returns 1 if `option` is present and true, or if `option` is absent
! and `default` is true.
! Otherwise it returns 0.
! The result is a `C_INT` that holds 1 or 0, not a logical value.
!
! The idea comes from the Fortran API of
! [gmsh](https://gitlab.onelab.info/gmsh/gmsh/-/blob/master/api/gmsh.f90).
!
! Returns:
!   `res` : `INTEGER(C_INT)` - 1 for true, 0 for false
!
! Examples
!
! - [test 1](|base|CInterface/examples/optval_c_bool_test_1.F90)

PURE FUNCTION optval_c_bool(default, option) RESULT(res)
  LOGICAL(LGT), INTENT(IN) :: default
  !! value to use when `option` is absent
  LOGICAL(LGT), OPTIONAL, INTENT(IN) :: option
  !! optional value, it takes precedence over `default`
  INTEGER(C_INT) :: res
  !! 1 for true, 0 for false

  res = MERGE(1_C_INT, 0_C_INT, default)
  IF (PRESENT(option)) res = MERGE(1_C_INT, 0_C_INT, option)
END FUNCTION optval_c_bool

END MODULE CInterface
