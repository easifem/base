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

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-29
! summary: Returns the tail or the last element of an array or a string.
!
! This module has two generic functions, `TAIL` and `LAST`.
!
! - `TAIL` returns all elements of a vector except the first one.
!   For a string, it returns all characters except the first one.
! - `LAST` returns the last element of a vector.
!   For a string, it returns the last character.
!
! `HEAD` from `HeadUtility` and `TAIL` split a vector into its first
! element and the rest.
!
! Both functions accept these input types:
!
! - integer vectors of kind `INT8`, `INT16`, `INT32` or `INT64`,
! - real vectors of kind `REAL32` or `REAL64`,
! - strings of type `CHARACTER(*)`.
!
! See also: [[TailUtility:TAIL]], [[TailUtility:LAST]]

MODULE TailUtility
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: TAIL
PUBLIC :: LAST

!----------------------------------------------------------------------------
!                                                                      Tail
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-29
! summary: Returns all but the first element of an integer vector.
!
! Returns `x(2:)`, the vector `x` without its first element.
! The result has the same kind as `x`.
! It has one element less than `x`.
!
! A vector of size one gives an empty result.
! An empty vector also gives an empty result.
!
! This block covers the kinds `INT8`, `INT16`, `INT32` and `INT64`.
!
! Returns:
!   ans : INTEGER, rank 1 - the elements `x(2:)`
!
! Formula:
!   $$ ans_i = x_{i+1}, \quad i = 1, \dots, n - 1 $$
!
! Examples
!
! - [test 1](|base|TailUtility/examples/Tail_test_1.F90)
! - [test 4](|base|TailUtility/examples/Tail_test_4.F90)
!   with strided sections
!
! See also: [[TailUtility:LAST]]

INTERFACE TAIL
  MODULE PURE FUNCTION tail_Int8(x) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT8) :: ans(SIZE(x) - 1)
    !! the elements `x(2:)`
  END FUNCTION tail_Int8

  MODULE PURE FUNCTION tail_Int16(x) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT16) :: ans(SIZE(x) - 1)
    !! the elements `x(2:)`
  END FUNCTION tail_Int16

  MODULE PURE FUNCTION tail_Int32(x) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT32) :: ans(SIZE(x) - 1)
    !! the elements `x(2:)`
  END FUNCTION tail_Int32

  MODULE PURE FUNCTION tail_Int64(x) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT64) :: ans(SIZE(x) - 1)
    !! the elements `x(2:)`
  END FUNCTION tail_Int64
END INTERFACE TAIL

!----------------------------------------------------------------------------
!                                                                      Tail
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-29
! summary: Returns all but the first element of a real vector.
!
! Returns `x(2:)`, the vector `x` without its first element.
! The result has the same kind as `x`.
! It has one element less than `x`.
!
! A vector of size one gives an empty result.
! An empty vector also gives an empty result.
!
! This block covers the kinds `REAL32` and `REAL64`.
!
! Returns:
!   ans : REAL, rank 1 - the elements `x(2:)`
!
! Formula:
!   $$ ans_i = x_{i+1}, \quad i = 1, \dots, n - 1 $$
!
! Examples
!
! - [test 2](|base|TailUtility/examples/Tail_test_2.F90)
! - [test 4](|base|TailUtility/examples/Tail_test_4.F90)
!   with an empty vector and a matrix row
!
! See also: [[TailUtility:LAST]]

INTERFACE TAIL
  MODULE PURE FUNCTION tail_Real32(x) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    REAL(REAL32) :: ans(SIZE(x) - 1)
    !! the elements `x(2:)`
  END FUNCTION tail_Real32

  MODULE PURE FUNCTION tail_Real64(x) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    REAL(REAL64) :: ans(SIZE(x) - 1)
    !! the elements `x(2:)`
  END FUNCTION tail_Real64
END INTERFACE TAIL

!----------------------------------------------------------------------------
!                                                                      Tail
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-29
! summary: Returns all but the first character of a string.
!
! Returns `x(2:)`, the string `x` without its first character.
! The result has length `LEN(x) - 1`.
!
! A string of length one gives an empty string.
! An empty string also gives an empty string.
!
! @note
! Trailing blanks of `x` stay in the result.
! Use `TAIL(TRIM(x))` to drop them first.
! @endnote
!
! Returns:
!   ans : CHARACTER(LEN(x) - 1) - the characters `x(2:)`
!
! Formula:
!   $$ ans = x_{2:n}, \quad n = \mathrm{LEN}(x) $$
!
! Examples
!
! - [test 3](|base|TailUtility/examples/Tail_test_3.F90)
! - [test 4](|base|TailUtility/examples/Tail_test_4.F90)
!   with an empty string
!
! See also: [[TailUtility:LAST]]

INTERFACE TAIL
  MODULE PURE FUNCTION tail_char(x) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: x
    !! input string, `LEN(x) = n`
    CHARACTER(LEN(x) - 1) :: ans
    !! the characters `x(2:)`
  END FUNCTION tail_char
END INTERFACE TAIL

!----------------------------------------------------------------------------
!                                                                      Last
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-29
! summary: Returns the last element of an integer vector.
!
! Returns `x(SIZE(x))`, the last element of the vector `x`.
! The result has the same kind as `x`.
!
! An empty vector gives 0.
!
! This block covers the kinds `INT8`, `INT16`, `INT32` and `INT64`.
!
! Returns:
!   ans : INTEGER - the last element of `x`
!
! Formula:
!   $$ ans = x_n, \quad n = \mathrm{SIZE}(x) $$
!
! Examples
!
! - [test 1](|base|TailUtility/examples/Last_test_1.F90)
! - [test 4](|base|TailUtility/examples/Last_test_4.F90)
!   with an empty vector
!
! See also: [[TailUtility:TAIL]]

INTERFACE LAST
  MODULE PURE FUNCTION last_Int8(x) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT8) :: ans
    !! the last element of `x`, or 0 if `x` is empty
  END FUNCTION last_Int8

  MODULE PURE FUNCTION last_Int16(x) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT16) :: ans
    !! the last element of `x`, or 0 if `x` is empty
  END FUNCTION last_Int16

  MODULE PURE FUNCTION last_Int32(x) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT32) :: ans
    !! the last element of `x`, or 0 if `x` is empty
  END FUNCTION last_Int32

  MODULE PURE FUNCTION last_Int64(x) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    INTEGER(INT64) :: ans
    !! the last element of `x`, or 0 if `x` is empty
  END FUNCTION last_Int64
END INTERFACE LAST

!----------------------------------------------------------------------------
!                                                                      Last
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-29
! summary: Returns the last element of a real vector.
!
! Returns `x(SIZE(x))`, the last element of the vector `x`.
! The result has the same kind as `x`.
!
! An empty vector gives 0.
!
! This block covers the kinds `REAL32` and `REAL64`.
!
! Returns:
!   ans : REAL - the last element of `x`
!
! Formula:
!   $$ ans = x_n, \quad n = \mathrm{SIZE}(x) $$
!
! Examples
!
! - [test 2](|base|TailUtility/examples/Last_test_2.F90)
! - [test 4](|base|TailUtility/examples/Last_test_4.F90)
!   with an empty vector
!
! See also: [[TailUtility:TAIL]]

INTERFACE LAST
  MODULE PURE FUNCTION last_Real32(x) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    REAL(REAL32) :: ans
    !! the last element of `x`, or 0 if `x` is empty
  END FUNCTION last_Real32

  MODULE PURE FUNCTION last_Real64(x) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) = n`
    REAL(REAL64) :: ans
    !! the last element of `x`, or 0 if `x` is empty
  END FUNCTION last_Real64
END INTERFACE LAST

!----------------------------------------------------------------------------
!                                                                      Last
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-29
! summary: Returns the last character of a string.
!
! Returns `x(LEN(x):LEN(x))`, the last character of the string `x`.
! The result always has length one.
!
! An empty string gives a blank.
!
! @note
! Trailing blanks count as characters.
! For a padded variable, the result is a blank.
! Use `LAST(TRIM(x))` to get the last non-blank character.
! @endnote
!
! Returns:
!   ans : CHARACTER(1) - the last character of `x`
!
! Formula:
!   $$ ans = x_{n:n}, \quad n = \mathrm{LEN}(x) $$
!
! Examples
!
! - [test 3](|base|TailUtility/examples/Last_test_3.F90)
! - [test 4](|base|TailUtility/examples/Last_test_4.F90)
!   with an empty string
!
! See also: [[TailUtility:TAIL]]

INTERFACE LAST
  MODULE PURE FUNCTION last_char(x) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: x
    !! input string, `LEN(x) = n`
    CHARACTER(1) :: ans
    !! the last character of `x`, or a blank if `x` is empty
  END FUNCTION last_char
END INTERFACE LAST

END MODULE TailUtility
