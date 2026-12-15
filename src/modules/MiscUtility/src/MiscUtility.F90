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
! date: 2022-08-05
! summary: Miscellaneous helper routines.
!
! This module collects small helper routines that do not belong to
! another utility module. They fall into these groups.
!
! - angle conversion: [[Radian]], [[Degrees]]
! - nearest point search: [[Loc_NearestPoint]], [[SearchNearestCoord]]
! - system helpers: [[ExecuteCommand]], [[GetUnitNo]]
! - integer helpers: [[Factorial]], [[ARTH]]
! - conversion to string: [[Int2Str]], [[Real2Str]]
! - array helpers: [[OuterDiff]], [[IMAXLOC]], [[IMINLOC]]
! - complex numbers: [[IMG]]
! - safe inverse trigonometric functions: `Safe_ACOS`, `Safe_ASIN`

MODULE MiscUtility
USE GlobalData, ONLY: DFP, I4B, LGT
USE GlobalData, ONLY: REAL32, REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: Radian
PUBLIC :: Degrees
PUBLIC :: SearchNearestCoord
PUBLIC :: ExecuteCommand
PUBLIC :: GetUnitNo
PUBLIC :: Factorial
PUBLIC :: Int2Str
PUBLIC :: Real2Str
PUBLIC :: ARTH
PUBLIC :: outerdiff
PUBLIC :: IMAXLOC
PUBLIC :: IMINLOC
PUBLIC :: IMG
PUBLIC :: LOC_NearestPoint
PUBLIC :: Safe_ACOS
PUBLIC :: Safe_ASIN

!----------------------------------------------------------------------------
!                                                                     Radian
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Converts an angle from degrees to radians.
!
! Returns the angle `deg` in radians.
!
! The argument can be a `REAL(DFP)` or an `INTEGER(I4B)` value.
! The result is always `REAL(DFP)`.
!
! Returns:
!   Ans : REAL(DFP) - angle in radians
!
! Formula:
!   $$\mathrm{Ans} = \frac{\mathrm{deg}}{180}\,\pi$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Radian_test_1.F90)
!
! See also: [[Degrees]]

INTERFACE Radian
  MODULE PURE FUNCTION radian_dfp(deg) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: deg
    !! angle in degrees
    REAL(DFP) :: Ans
    !! angle in radians
  END FUNCTION radian_dfp

  MODULE PURE FUNCTION radian_int(deg) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: deg
    !! angle in degrees
    REAL(DFP) :: Ans
    !! angle in radians
  END FUNCTION radian_int
END INTERFACE Radian

!----------------------------------------------------------------------------
!                                                                    Degrees
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Converts an angle from radians to degrees.
!
! Returns the angle `rad` in degrees.
!
! It uses the same value of pi as [[Radian]]. Hence `Degrees(Radian(x))`
! gives back `x`, up to rounding.
!
! Returns:
!   Ans : REAL(DFP) - angle in degrees
!
! Formula:
!   $$\mathrm{Ans} = \frac{\mathrm{rad}}{\pi}\,180$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Degrees_test_1.F90)
!
! See also: [[Radian]]

INTERFACE Degrees
  MODULE PURE FUNCTION degrees_dfp(rad) RESULT(Ans)
    REAL(DFP), INTENT(IN) :: rad
    !! angle in radians
    REAL(DFP) :: Ans
    !! angle in degrees
  END FUNCTION degrees_dfp
END INTERFACE Degrees

!----------------------------------------------------------------------------
!                                                           Loc_NearestPoint
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns the column of an array of points nearest to a point.
!
! Returns the index of the point in `Array` that is nearest to `x`.
!
! `Array` holds the points in xij format. Column `i` is the point
! `Array(:, i)`. The function returns the column with the smallest
! Euclidean distance to `x`. Points can have any number of coordinates.
!
! If several columns have the same distance, it returns the first one.
!
! The function skips columns that contain a NaN or an infinite value.
! It returns 0 if `Array` has no other columns.
!
! @note
! `SIZE(Array, 1)` must equal `SIZE(x)`. Otherwise the routine prints
! an error message and stops the program with `ERROR STOP`.
! @endnote
!
! Changes:
!   - 2026-12-12: Returns 0 for no points, and skips NaN columns
!   - 2026-12-12: an error gives an exit status that is not 0
!
! Returns:
!   id : INTEGER(I4B) - index of the nearest column, or 0
!
! Formula:
!   $$\mathrm{id} = \arg\min_{i} \left\| \mathrm{Array}(:, i) - x
!     \right\|_2$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Loc_NearestPoint_test_1.F90)
! - [test 2](|base|MiscUtility/examples/Loc_NearestPoint_test_2.F90)
! - [test 3](|base|MiscUtility/examples/Loc_NearestPoint_test_3.F90)
!   no points, and columns with NaN
! - [test 4](|base|MiscUtility/examples/Loc_NearestPoint_test_4.F90)
!   exit status after an error
!
! See also: [[SearchNearestCoord]]

INTERFACE Loc_NearestPoint
  MODULE FUNCTION Loc_Nearest_Point(Array, x) RESULT(id)
    REAL(DFP), INTENT(IN) :: Array(:, :)
    !! points in xij format, one point per column,
    !! `SIZE(Array, 1) = SIZE(x)`
    REAL(DFP), INTENT(IN) :: x(:)
    !! the point to search for
    INTEGER(I4B) :: id
    !! column of `Array` nearest to `x`, 0 if there is none
  END FUNCTION Loc_Nearest_Point
END INTERFACE Loc_NearestPoint

!----------------------------------------------------------------------------
!                                                         SearchNearestCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Another name for Loc_NearestPoint.
!
! `SearchNearestCoord(Array, x)` is another name for
! `Loc_NearestPoint(Array, x)`. It returns the index of the column of
! `Array` nearest to `x`. The arguments are the same as in
! [[Loc_NearestPoint]].
!
! Returns:
!   id : INTEGER(I4B) - index of the nearest column
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/SearchNearestCoord_test_1.F90)
!
! See also: [[Loc_NearestPoint]]

INTERFACE SearchNearestCoord
  MODULE PROCEDURE Loc_Nearest_Point
END INTERFACE SearchNearestCoord

!----------------------------------------------------------------------------
!                                                             ExecuteCommand
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Runs a system command and waits for it to finish.
!
! Runs the system command `CMD` and waits for it to finish.
!
! A command fails when its exit status is not 0, or when the system
! cannot run it.
!
! If `exitStat` is present, it returns the exit status of the command.
! A failing command does not stop the program in this case. If the
! system cannot run the command, `exitStat` is not 0.
!
! If `exitStat` is absent, a failing command is an error. The routine
! then prints an error message and stops the program. It stops with
! `ERROR STOP`, so the exit status of the program is not 0.
!
! @note
! The error messages contain `Str`. Use it to name the calling
! routine. Pass an empty string if you do not need it.
! @endnote
!
! Changes:
!   - 2026-12-12: an error gives an exit status that is not 0
!   - 2026-12-12: never stops the program if `exitStat` is present
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/ExecuteCommand_test_1.F90)
! - [test 2](|base|MiscUtility/examples/ExecuteCommand_test_2.F90)
!   exit status after an error
! - [test 3](|base|MiscUtility/examples/ExecuteCommand_test_3.F90)
!   a command that the system cannot run

INTERFACE ExecuteCommand
  MODULE SUBROUTINE exe_cmd(CMD, Str, exitStat)
    CHARACTER(LEN=*), INTENT(IN) :: CMD
    !! the command to run
    CHARACTER(LEN=*), INTENT(IN) :: Str
    !! extra text for the error messages
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: exitStat
    !! exit status of the command, not 0 if it fails
  END SUBROUTINE exe_cmd
END INTERFACE ExecuteCommand

!----------------------------------------------------------------------------
!                                                                  GetUnitNo
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns a unit number that is not connected to a file.
!
! Returns a unit number that is not connected to a file.
!
! The function searches the unit numbers 10 to 1000. It returns the
! first one that exists and is not connected. If it finds none, it
! prints an error message and stops the program with `ERROR STOP`.
!
! @note
! The function only finds a free unit. It does not open it. Open the
! unit before you call `GetUnitNo` again. Otherwise you get the same
! number.
! @endnote
!
! Changes:
!   - 2026-12-12: an error gives an exit status that is not 0
!
! Returns:
!   ans : INTEGER(I4B) - a free unit number, `10 <= ans <= 1000`
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/GetUnitNo_test_1.F90)

INTERFACE GetUnitNo
  MODULE FUNCTION getUnitNo_1() RESULT(ans)
    INTEGER(I4B) :: ans
    !! a free unit number
  END FUNCTION getUnitNo_1
END INTERFACE GetUnitNo

!----------------------------------------------------------------------------
!                                                                  Factorial
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Returns the factorial of an integer.
!
! Returns the factorial `N!` of an integer as a real number.
!
! The value `0!` is 1. For a negative `N` the function returns 0.
!
! @note
! In double precision the result is exact up to `N = 22`. It overflows
! for `N > 170`. Use `LOG_GAMMA` for larger `N`.
! @endnote
!
! Changes:
!   - 2026-12-12: the result is `REAL(DFP)` instead of `INTEGER(I4B)`,
!     which overflowed for `N > 12`
!
! Returns:
!   Ans : REAL(DFP) - the factorial `N!`
!
! Formula:
!   $$\mathrm{Ans} = N! = \prod_{k=1}^{N} k, \qquad 0! = 1$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Factorial_test_1.F90)
! - [test 2](|base|MiscUtility/examples/Factorial_test_2.F90)
!   negative integers
! - [test 3](|base|MiscUtility/examples/Factorial_test_3.F90)
!   large integers

INTERFACE
  MODULE PURE FUNCTION Factorial(N) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: N
    !! the integer, `N <= 170`
    REAL(DFP) :: Ans
    !! the factorial `N!`
  END FUNCTION Factorial
END INTERFACE

!----------------------------------------------------------------------------
!                                                                    Int2Str
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Converts an integer to a string.
!
! Returns the integer `I` as a string.
!
! The digits start at the left. The result has length 20 and trailing
! blanks. Use `TRIM(Int2Str(I))` to remove them.
!
! Changes:
!   - 2026-12-12: the length is 20, it was 15. So all 64-bit integers fit
!
! Returns:
!   ans : CHARACTER(LEN=20) - the digits of `I`, left adjusted
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Int2Str_test_1.F90)
!
! See also: [[Real2Str]]

INTERFACE
  MODULE PURE FUNCTION Int2Str(I) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: I
    !! the integer
    CHARACTER(LEN=20) :: ans
    !! the digits of `I`, left adjusted
  END FUNCTION Int2Str
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   Real2Str
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Converts a real number to a string.
!
! Returns the real number `I` as a string.
!
! The argument can be a single or a double precision real. The result
! starts at the left.
!
! - A single precision real has 7 significant digits, format `G17.7`.
!   For example, `1.5` gives `"1.500000"`.
! - A double precision real has 12 significant digits, format
!   `G20.12E3`. For example, `1.5` gives `"1.50000000000"`.
!
! Very large or very small values have an exponent.
!
! The result has length 20 and trailing blanks. Use `TRIM(Real2Str(I))`
! to remove them.
!
! Changes:
!   - 2026-12-12: double precision reals have 12 digits instead of 7, and
!     exponents of three digits have the letter E
!
! Returns:
!   ans : CHARACTER(LEN=20) - `I` written as text, left adjusted
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Real2Str_test_1.F90)
! - [test 2](|base|MiscUtility/examples/Real2Str_test_2.F90)
!   digits and exponent of double precision reals
!
! See also: [[Int2Str]]

INTERFACE Real2Str
  MODULE PURE FUNCTION SP2Str(I) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: I
    !! the real number, single precision
    CHARACTER(LEN=20) :: ans
    !! `I` written as text, left adjusted
  END FUNCTION SP2Str

  MODULE PURE FUNCTION DP2Str(I) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: I
    !! the real number, double precision
    CHARACTER(LEN=20) :: ans
    !! `I` written as text, left adjusted
  END FUNCTION DP2Str
END INTERFACE Real2Str

!----------------------------------------------------------------------------
!                                                                       ARTH
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns an arithmetic progression.
!
! Returns the `n` terms `first, first + increment, ...` of an
! arithmetic progression.
!
! The function works for `REAL(Real32)`, `REAL(Real64)` and
! `INTEGER(I4B)`. If `n <= 0`, the result is empty.
!
! @note
! For reals and `n > 16`, the function builds the terms in doubling
! blocks. The last digits can then differ slightly from
! `first + (k - 1) * increment`.
! @endnote
!
! Returns:
!   ans : rank 1, same type as `first` - the progression, `SIZE = n`
!
! Formula:
!   $$\mathrm{ans}_k = \mathrm{first} + (k - 1)\,\mathrm{increment},
!     \qquad k = 1, \ldots, n$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/ARTH_test_1.F90)
! - [test 2](|base|MiscUtility/examples/ARTH_test_2.F90)

INTERFACE ARTH
  MODULE PURE FUNCTION arth_r(first, increment, n) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: first, increment
    !! first term and step between two terms
    INTEGER(I4B), INTENT(IN) :: n
    !! number of terms
    REAL(REAL32) :: ans(n)
    !! the progression
  END FUNCTION arth_r

  MODULE PURE FUNCTION arth_d(first, increment, n) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: first, increment
    !! first term and step between two terms
    INTEGER(I4B), INTENT(IN) :: n
    !! number of terms
    REAL(REAL64) :: ans(n)
    !! the progression
  END FUNCTION arth_d

  MODULE PURE FUNCTION arth_i(first, increment, n) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: first, increment, n
    !! first term, step between two terms, and number of terms
    INTEGER(I4B) :: ans(n)
    !! the progression
  END FUNCTION arth_i
END INTERFACE ARTH

!----------------------------------------------------------------------------
!                                                                  OuterDiff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns the outer difference of two vectors.
!
! Returns the matrix of all differences `a(i) - b(j)`.
!
! The function works for `REAL(Real32)`, `REAL(Real64)` and
! `INTEGER(I4B)` vectors. The vectors `a` and `b` must have the same
! type.
!
! Returns:
!   ans : rank 2, same type as `a` - `SHAPE(ans) = [SIZE(a), SIZE(b)]`
!
! Formula:
!   $$\mathrm{ans}_{ij} = a_i - b_j$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/OuterDiff_test_1.F90)

INTERFACE OuterDiff
  MODULE PURE FUNCTION OUTERDIFF_R(a, b) RESULT(ans)
    REAL(REAL32), DIMENSION(:), INTENT(IN) :: a, b
    !! the two vectors
    REAL(REAL32), DIMENSION(SIZE(a), SIZE(b)) :: ans
    !! the differences, `ans(i, j) = a(i) - b(j)`
  END FUNCTION OUTERDIFF_R

  MODULE PURE FUNCTION OUTERDIFF_D(a, b) RESULT(ans)
    REAL(REAL64), DIMENSION(:), INTENT(IN) :: a, b
    !! the two vectors
    REAL(REAL64), DIMENSION(SIZE(a), SIZE(b)) :: ans
    !! the differences, `ans(i, j) = a(i) - b(j)`
  END FUNCTION OUTERDIFF_D

  MODULE PURE FUNCTION OUTERDIFF_I(a, b) RESULT(ans)
    INTEGER(I4B), DIMENSION(:), INTENT(IN) :: a, b
    !! the two vectors
    INTEGER(I4B), DIMENSION(SIZE(a), SIZE(b)) :: ans
    !! the differences, `ans(i, j) = a(i) - b(j)`
  END FUNCTION OUTERDIFF_I
END INTERFACE OuterDiff

!----------------------------------------------------------------------------
!                                                                    IMAXLOC
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns the index of the largest entry of a vector.
!
! Returns the index of the largest entry of a vector as a scalar.
! This is the intrinsic `MAXLOC` for a rank 1 array, without the array
! result.
!
! The function works for `REAL(DFP)` and `INTEGER(I4B)` vectors.
!
! If the largest value occurs more than once, the function returns the
! first index. For an empty vector, it returns 0.
!
! Changes:
!   - 2026-12-12: the dummy argument is `arr` for integers too, it was
!     `iarr`
!
! Returns:
!   ans : INTEGER(I4B) - index of the largest entry
!
! Formula:
!   $$\mathrm{ans} = \min \{\, i : \mathrm{arr}_i = \max_j
!     \mathrm{arr}_j \,\}$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/IMAXLOC_test_1.F90)
! - [test 2](|base|MiscUtility/examples/IMAXLOC_test_2.F90)
!   with the keyword `arr`
!
! See also: [[IMINLOC]]

INTERFACE IMAXLOC
  MODULE PURE FUNCTION IMAXLOC_R(arr) RESULT(ans)
    REAL(DFP), INTENT(IN) :: arr(:)
    !! the vector
    INTEGER(I4B) :: ans
    !! index of the largest entry
  END FUNCTION IMAXLOC_R

  MODULE PURE FUNCTION IMAXLOC_I(arr) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: arr(:)
    !! the vector
    INTEGER(I4B) :: ans
    !! index of the largest entry
  END FUNCTION IMAXLOC_I
END INTERFACE IMAXLOC

!----------------------------------------------------------------------------
!                                                                    IMINLOC
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns the index of the smallest entry of a vector.
!
! Returns the index of the smallest entry of a vector as a scalar.
! This is the intrinsic `MINLOC` for a rank 1 array, without the array
! result.
!
! The function works for `REAL(DFP)` and `INTEGER(I4B)` vectors.
!
! If the smallest value occurs more than once, the function returns the
! first index. For an empty vector, it returns 0.
!
! Changes:
!   - 2026-12-12: the dummy argument is `arr` for integers too, it was
!     `iarr`
!
! Returns:
!   ans : INTEGER(I4B) - index of the smallest entry
!
! Formula:
!   $$\mathrm{ans} = \min \{\, i : \mathrm{arr}_i = \min_j
!     \mathrm{arr}_j \,\}$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/IMINLOC_test_1.F90)
! - [test 2](|base|MiscUtility/examples/IMINLOC_test_2.F90)
!
! See also: [[IMAXLOC]]

INTERFACE IMINLOC
  MODULE PURE FUNCTION IMINLOC_R(arr) RESULT(ans)
    REAL(DFP), INTENT(IN) :: arr(:)
    !! the vector
    INTEGER(I4B) :: ans
    !! index of the smallest entry
  END FUNCTION IMINLOC_R

  MODULE PURE FUNCTION IMINLOC_I(arr) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: arr(:)
    !! the vector
    INTEGER(I4B) :: ans
    !! index of the smallest entry
  END FUNCTION IMINLOC_I
END INTERFACE IMINLOC

!----------------------------------------------------------------------------
!                                                                        IMG
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-03-05
! summary: Returns the imaginary part of a complex number.
!
! Returns the imaginary part of `x`. It gives the same value as the
! intrinsic `AIMAG(x)`.
!
! The function is elemental. It works for `COMPLEX(REAL32)` and
! `COMPLEX(REAL64)`.
!
! Returns:
!   ans : REAL, same kind as `x` - imaginary part of `x`
!
! Formula:
!   $$x = a + b\,i \quad\Rightarrow\quad \mathrm{ans} = b$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/IMG_test_1.F90)

INTERFACE IMG
  MODULE ELEMENTAL FUNCTION IMG_1(x) RESULT(ans)
    COMPLEX(REAL32), INTENT(IN) :: x
    !! complex number
    REAL(REAL32) :: ans
    !! imaginary part of `x`
  END FUNCTION IMG_1

  MODULE ELEMENTAL FUNCTION IMG_2(x) RESULT(ans)
    COMPLEX(REAL64), INTENT(IN) :: x
    !! complex number
    REAL(REAL64) :: ans
    !! imaginary part of `x`
  END FUNCTION IMG_2
END INTERFACE IMG

!----------------------------------------------------------------------------
!                                                                  Safe_ACOS
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: ACOS that clamps its argument to [-1, 1].
!
! Returns `ACOS(c)` after clamping `c` to the interval `[-1, 1]`.
!
! Round-off can push a cosine slightly above 1 or below -1. The
! intrinsic `ACOS` then returns NaN. Clamping avoids this.
!
! The function is elemental. The result is NaN when `c` is NaN.
!
! Changes:
!   - 2026-12-12: a NaN argument always gives NaN
!
! Returns:
!   ans : REAL(DFP) - angle in `[0, pi]`
!
! Formula:
!   $$\mathrm{ans} = \arccos\left(\min(\max(c, -1), 1)\right)$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Safe_ACOS_test_1.F90)
! - [test 2](|base|MiscUtility/examples/Safe_ACOS_test_2.F90)
!
! See also: [[Safe_ASIN]]

INTERFACE
  MODULE ELEMENTAL FUNCTION SAFE_ACOS(c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: c
    !! the cosine
    REAL(DFP) :: ans
    !! angle in `[0, pi]`
  END FUNCTION SAFE_ACOS
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  Safe_ASIN
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: ASIN that clamps its argument to [-1, 1].
!
! Returns `ASIN(s)` after clamping `s` to the interval `[-1, 1]`.
!
! Round-off can push a sine slightly above 1 or below -1. The
! intrinsic `ASIN` then returns NaN. Clamping avoids this.
!
! The function is elemental. The result is NaN when `s` is NaN.
!
! Changes:
!   - 2026-12-12: a NaN argument always gives NaN
!
! Returns:
!   ans : REAL(DFP) - angle in `[-pi/2, pi/2]`
!
! Formula:
!   $$\mathrm{ans} = \arcsin\left(\min(\max(s, -1), 1)\right)$$
!
! Examples
!
! - [test 1](|base|MiscUtility/examples/Safe_ASIN_test_1.F90)
! - [test 2](|base|MiscUtility/examples/Safe_ASIN_test_2.F90)
!
! See also: [[Safe_ACOS]]

INTERFACE
  MODULE ELEMENTAL FUNCTION SAFE_ASIN(s) RESULT(ans)
    REAL(DFP), INTENT(IN) :: s
    !! the sine
    REAL(DFP) :: ans
    !! angle in `[-pi/2, pi/2]`
  END FUNCTION SAFE_ASIN
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MiscUtility
