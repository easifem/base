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
! date: 2021-03-22
! summary: Returns the first element of an array or a string.
!
! This module contains the generic function `HEAD`.
! It returns the first element of a vector or the first character of a
! string.
!
! `HEAD` works with these types:
!
! - integer vectors of kind `INT8`, `INT16`, `INT32` and `INT64`,
! - real vectors of kind `REAL32` and `REAL64`,
! - strings of type `CHARACTER(*)`.

MODULE HeadUtility
USE GlobalData, ONLY: DFP, I4B, LGT
USE GlobalData, ONLY: INT8, INT16, INT32, INT64
USE GlobalData, ONLY: REAL32, REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: HEAD

!----------------------------------------------------------------------------
!                                                                     Head
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the first element of an integer vector.
!
! Returns the first element of the integer vector `x`.
! The result has the same kind as `x`.
!
! @note
! `x` must hold at least one element. The size is not checked.
! An empty vector gives an undefined result.
! @endnote
!
! Returns:
!   ans : INTEGER - the first element of `x`, same kind as `x`
!
! Formula:
!   $$\mathrm{ans} = x_1$$
!
! Examples
!
! - [test 1](|base|Utility/examples/Head_test_1.F90)

INTERFACE HEAD
  MODULE PURE FUNCTION head_Int8(x) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) >= 1`
    INTEGER(INT8) :: ans
    !! first element of `x`
  END FUNCTION head_Int8

  MODULE PURE FUNCTION head_Int16(x) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) >= 1`
    INTEGER(INT16) :: ans
    !! first element of `x`
  END FUNCTION head_Int16

  MODULE PURE FUNCTION head_Int32(x) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) >= 1`
    INTEGER(INT32) :: ans
    !! first element of `x`
  END FUNCTION head_Int32

  MODULE PURE FUNCTION head_Int64(x) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) >= 1`
    INTEGER(INT64) :: ans
    !! first element of `x`
  END FUNCTION head_Int64
END INTERFACE HEAD

!----------------------------------------------------------------------------
!                                                                     Head
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the first element of a real vector.
!
! Returns the first element of the real vector `x`.
! The result has the same kind as `x`.
!
! @note
! `x` must hold at least one element. The size is not checked.
! An empty vector gives an undefined result.
! @endnote
!
! Returns:
!   ans : REAL - the first element of `x`, same kind as `x`
!
! Formula:
!   $$\mathrm{ans} = x_1$$
!
! Examples
!
! - [test 2](|base|Utility/examples/Head_test_2.F90)

INTERFACE HEAD
  MODULE PURE FUNCTION head_Real32(x) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) >= 1`
    REAL(REAL32) :: ans
    !! first element of `x`
  END FUNCTION head_Real32

  MODULE PURE FUNCTION head_Real64(x) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: x(:)
    !! input vector, `SIZE(x) >= 1`
    REAL(REAL64) :: ans
    !! first element of `x`
  END FUNCTION head_Real64
END INTERFACE HEAD

!----------------------------------------------------------------------------
!                                                                      Head
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the first character of a string.
!
! Returns the first character of the string `x`.
! The result always has length one.
!
! The result keeps the case of the character.
! If `x` starts with a blank, the result is a blank.
!
! @note
! `x` must hold at least one character. The length is not checked.
! An empty string gives an undefined result.
! @endnote
!
! Returns:
!   ans : CHARACTER(1) - the first character of `x`
!
! Formula:
!   $$\mathrm{ans} = x_{1:1}$$
!
! Examples
!
! - [test 3](|base|Utility/examples/Head_test_3.F90)

INTERFACE HEAD
  MODULE PURE FUNCTION head_char(x) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: x
    !! input string, `LEN(x) >= 1`
    CHARACTER(1) :: ans
    !! first character of `x`
  END FUNCTION head_char
END INTERFACE HEAD

END MODULE HeadUtility
