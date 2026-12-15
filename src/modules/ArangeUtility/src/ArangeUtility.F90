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

MODULE ArangeUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE
PUBLIC :: Arange

!----------------------------------------------------------------------------
!                                                            Arange@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Returns evenly spaced `REAL64` values from `istart` to `iend`.
!
! Returns a vector of `REAL64` values that starts at `istart` and
! grows by `increment`. The default `increment` is 1.0.
!
! The vector includes `iend` when the increment reaches it, apart from
! round-off. Otherwise it stops before `iend`. For example,
! `Arange(0.0, 2.6, 1.0)` returns 0, 1 and 2.
!
! If `increment` points away from `iend`, the result is empty.
!
! @warning
! `increment` must not be zero.
! Otherwise the routine stops the program with `ERROR STOP`.
! @endwarning
!
! Changes:
!   - 2026-12-12: the values do not go past `iend`
!   - 2026-12-12: a zero `increment` stops the program
!
! Examples
!
! - [test 3](|base|ArangeUtility/examples/Arange_test_3.F90)
! - [test 6](|base|ArangeUtility/examples/Arange_test_6.F90)
!   values do not go past `iend`
! - [test 7](|base|ArangeUtility/examples/Arange_test_7.F90)
!   zero `increment`
!
! See also: [[Arange_Real32]], [[Arange_Int32]]

INTERFACE Arange
  MODULE PURE FUNCTION Arange_Real64(istart, iend, increment) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: istart
    !! first value of the vector
    REAL(REAL64), INTENT(IN) :: iend
    !! value at which the vector stops
    REAL(REAL64), INTENT(IN), OPTIONAL :: increment
    !! step between two values; default 1.0
    REAL(REAL64), DIMENSION(:), ALLOCATABLE :: ans
    !! the vector of values
  END FUNCTION Arange_Real64
END INTERFACE Arange

!----------------------------------------------------------------------------
!                                                            Arange@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Returns evenly spaced `REAL32` values from `istart` to `iend`.
!
! Returns a vector of `REAL32` values that starts at `istart` and
! grows by `increment`. The default `increment` is 1.0.
!
! The vector includes `iend` when the increment reaches it, apart from
! round-off. Otherwise it stops before `iend`. For example,
! `Arange(0.0, 2.6, 1.0)` returns 0, 1 and 2.
!
! If `increment` points away from `iend`, the result is empty.
!
! @warning
! `increment` must not be zero.
! Otherwise the routine stops the program with `ERROR STOP`.
! @endwarning
!
! Changes:
!   - 2026-12-12: the values do not go past `iend`
!   - 2026-12-12: a zero `increment` stops the program
!
! Examples
!
! - [test 1](|base|ArangeUtility/examples/Arange_test_1.F90)
! - [test 6](|base|ArangeUtility/examples/Arange_test_6.F90)
!   values do not go past `iend`
! - [test 7](|base|ArangeUtility/examples/Arange_test_7.F90)
!   zero `increment`
!
! See also: [[Arange_Real64]], [[Arange_Int32]]

INTERFACE Arange
  MODULE PURE FUNCTION Arange_Real32(istart, iend, increment) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: istart
    !! first value of the vector
    REAL(REAL32), INTENT(IN) :: iend
    !! value at which the vector stops
    REAL(REAL32), INTENT(IN), OPTIONAL :: increment
    !! step between two values; default 1.0
    REAL(REAL32), DIMENSION(:), ALLOCATABLE :: ans
    !! the vector of values
  END FUNCTION Arange_Real32
END INTERFACE Arange

!----------------------------------------------------------------------------
!                                                           Arange@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-17
! summary: Returns evenly spaced integers from `istart` to `iend`.
!
! Returns a vector of integers that starts at `istart` and grows by
! `increment`. The default `increment` is 1.
!
! The vector includes `iend` when the increment reaches it. Otherwise
! it stops before `iend`. The kinds `INT8`, `INT16`, `INT32` and `INT64`
! each have their own version.
!
! For example, `Arange(1, 10, 3)` returns 1, 4, 7 and 10.
! `Arange(1, 10, 2)` returns 1, 3, 5, 7 and 9.
!
! A negative `increment` gives a decreasing vector.
!
! If `increment` points away from `iend`, the result is empty. For
! example, `Arange(5, 4, 2)` is empty.
!
! @warning
! `increment` must not be zero.
! Otherwise the routine stops the program with `ERROR STOP`.
! @endwarning
!
! @warning
! The `INT64` version gives a wrong result if `iend - istart`, or the
! count, does not fit in `INT64`.
! @endwarning
!
! Changes:
!   - 2026-12-12: `INT8`, `INT16` and `INT32` ranges can span the whole
!     range of their kind
!   - 2026-12-12: the result is empty whenever `increment` points away
!     from `iend`
!   - 2026-12-12: a zero `increment` stops the program
!
! Examples
!
! - [test 1](|base|ArangeUtility/examples/Arange_test_1.F90)
! - [test 2](|base|ArangeUtility/examples/Arange_test_2.F90)
!   with and without increment, negative values and empty ranges
! - [test 4](|base|ArangeUtility/examples/Arange_test_4.F90)
!   ranges near the limits of the kind
! - [test 5](|base|ArangeUtility/examples/Arange_test_5.F90)
!   `increment` points away from `iend`
! - [test 7](|base|ArangeUtility/examples/Arange_test_7.F90)
!   zero `increment`
!
! See also: [[Arange_Real64]], [[Arange_Real32]]

INTERFACE Arange
  MODULE PURE FUNCTION Arange_Int8(istart, iend, increment) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: istart
    !! first value of the vector
    INTEGER(INT8), INTENT(IN) :: iend
    !! value at which the vector stops
    INTEGER(INT8), INTENT(IN), OPTIONAL :: increment
    !! step between two values; default 1
    INTEGER(INT8), DIMENSION(:), ALLOCATABLE :: ans
    !! the vector of values
  END FUNCTION Arange_Int8

  MODULE PURE FUNCTION Arange_Int16(istart, iend, increment) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: istart
    !! first value of the vector
    INTEGER(INT16), INTENT(IN) :: iend
    !! value at which the vector stops
    INTEGER(INT16), INTENT(IN), OPTIONAL :: increment
    !! step between two values; default 1
    INTEGER(INT16), DIMENSION(:), ALLOCATABLE :: ans
    !! the vector of values
  END FUNCTION Arange_Int16

  MODULE PURE FUNCTION Arange_Int32(istart, iend, increment) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: istart
    !! first value of the vector
    INTEGER(INT32), INTENT(IN) :: iend
    !! value at which the vector stops
    INTEGER(INT32), INTENT(IN), OPTIONAL :: increment
    !! step between two values; default 1
    INTEGER(INT32), DIMENSION(:), ALLOCATABLE :: ans
    !! the vector of values
  END FUNCTION Arange_Int32

  MODULE PURE FUNCTION Arange_Int64(istart, iend, increment) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: istart
    !! first value of the vector
    INTEGER(INT64), INTENT(IN) :: iend
    !! value at which the vector stops
    INTEGER(INT64), INTENT(IN), OPTIONAL :: increment
    !! step between two values; default 1
    INTEGER(INT64), DIMENSION(:), ALLOCATABLE :: ans
    !! the vector of values
  END FUNCTION Arange_Int64
END INTERFACE Arange

END MODULE ArangeUtility
