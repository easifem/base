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
! date: 2023-06-27
! summary: Median of three entries of a vector.
!
! This module holds two median-of-three routines. They choose the pivot
! in the quick sort step of `IntroSort` and `ArgIntroSort`.
!
! - [[Median]] sorts three entries of a vector in place. The median
!   ends up in the middle one.
! - [[ArgMedian]] does the same on an index vector. It leaves the
!   values unchanged.
!
! Both work for integer and real vectors.

MODULE MedianUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE

PRIVATE
PUBLIC :: Median
PUBLIC :: ArgMedian

!----------------------------------------------------------------------------
!                                                                  Median
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Sorts three entries of a vector and puts the median in the
!   middle.
!
! Sorts three entries of `this` in place, in ascending order. The
! entries are `this(left)`, `this(mid)` and `this(right)`.
!
! After the call, `this(mid)` is the median of the three values.
! `this(left)` is the smallest and `this(right)` is the largest.
!
! All other entries of `this` keep their values.
!
! The order follows the arguments, not the positions. The largest
! value goes to the position `right`, even when `right < left`.
!
! It works for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32` and
! `REAL64` vectors.
!
! @note
! The routine does not check its input. The three positions must be
! distinct and lie in the range `1` to `SIZE(this)`.
! @endnote
!
! Formula:
!   $$\mathrm{this}(\mathrm{left}) \le \mathrm{this}(\mathrm{mid})
!     \le \mathrm{this}(\mathrm{right})$$
!
! Examples
!
! - [test 1](|base|Utility/examples/Median_test_1.F90)
!   with integer values
! - [test 2](|base|Utility/examples/Median_test_2.F90)
!   with real values
!
! See also: [[ArgMedian]]

INTERFACE Median
  MODULE PURE SUBROUTINE Median_Int8(this, left, mid, right)
    INTEGER(INT8), INTENT(INOUT) :: this(:)
    !! vector, three entries are sorted in place
    INTEGER(I4B), INTENT(IN) :: left
    !! position that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position that gets the largest value
  END SUBROUTINE Median_Int8

  MODULE PURE SUBROUTINE Median_Int16(this, left, mid, right)
    INTEGER(INT16), INTENT(INOUT) :: this(:)
    !! vector, three entries are sorted in place
    INTEGER(I4B), INTENT(IN) :: left
    !! position that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position that gets the largest value
  END SUBROUTINE Median_Int16

  MODULE PURE SUBROUTINE Median_Int32(this, left, mid, right)
    INTEGER(INT32), INTENT(INOUT) :: this(:)
    !! vector, three entries are sorted in place
    INTEGER(I4B), INTENT(IN) :: left
    !! position that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position that gets the largest value
  END SUBROUTINE Median_Int32

  MODULE PURE SUBROUTINE Median_Int64(this, left, mid, right)
    INTEGER(INT64), INTENT(INOUT) :: this(:)
    !! vector, three entries are sorted in place
    INTEGER(I4B), INTENT(IN) :: left
    !! position that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position that gets the largest value
  END SUBROUTINE Median_Int64

  MODULE PURE SUBROUTINE Median_Real32(this, left, mid, right)
    REAL(REAL32), INTENT(INOUT) :: this(:)
    !! vector, three entries are sorted in place
    INTEGER(I4B), INTENT(IN) :: left
    !! position that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position that gets the largest value
  END SUBROUTINE Median_Real32

  MODULE PURE SUBROUTINE Median_Real64(this, left, mid, right)
    REAL(REAL64), INTENT(INOUT) :: this(:)
    !! vector, three entries are sorted in place
    INTEGER(I4B), INTENT(IN) :: left
    !! position that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position that gets the largest value
  END SUBROUTINE Median_Real64
END INTERFACE Median

!----------------------------------------------------------------------------
!                                                             ArgMedian
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Sorts three entries of an index vector by the values they
!   point to.
!
! Reorders three entries of the index vector `indx`. Afterwards the
! values they point to are in ascending order. The vector `this` is
! not changed.
!
! After the call, `this(indx(mid))` is the median of the three values.
! `this(indx(left))` is the smallest and `this(indx(right))` is the
! largest.
!
! Only `indx(left)`, `indx(mid)` and `indx(right)` can change. Other
! entries of `indx` keep their values.
!
! It works for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32` and
! `REAL64` values. The vector `indx` is always `INTEGER(I4B)`.
!
! @note
! The sort is not stable. Indices that point to equal values can change
! their relative order.
! @endnote
!
! @note
! The routine does not check its input. Each entry of `indx` used here
! must be a valid position in `this`. The values `left`, `mid` and
! `right` must be distinct, valid positions in `indx`.
! @endnote
!
! Formula:
!   $$\mathrm{this}(\mathrm{indx}(\mathrm{left}))
!     \le \mathrm{this}(\mathrm{indx}(\mathrm{mid}))
!     \le \mathrm{this}(\mathrm{indx}(\mathrm{right}))$$
!
! Examples
!
! - [test 1](|base|Utility/examples/ArgMedian_test_1.F90)
!   with integer values
! - [test 2](|base|Utility/examples/ArgMedian_test_2.F90)
!   with real values
!
! See also: [[Median]]

INTERFACE ArgMedian
  MODULE PURE SUBROUTINE ArgMedian_Int8(this, indx, left, mid, right)
    INTEGER(INT8), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: indx(:)
    !! positions in `this`, three entries are reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! position in `indx` that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position in `indx` that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position in `indx` that gets the largest value
  END SUBROUTINE ArgMedian_Int8

  MODULE PURE SUBROUTINE ArgMedian_Int16(this, indx, left, mid, right)
    INTEGER(INT16), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: indx(:)
    !! positions in `this`, three entries are reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! position in `indx` that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position in `indx` that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position in `indx` that gets the largest value
  END SUBROUTINE ArgMedian_Int16

  MODULE PURE SUBROUTINE ArgMedian_Int32(this, indx, left, mid, right)
    INTEGER(INT32), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: indx(:)
    !! positions in `this`, three entries are reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! position in `indx` that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position in `indx` that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position in `indx` that gets the largest value
  END SUBROUTINE ArgMedian_Int32

  MODULE PURE SUBROUTINE ArgMedian_Int64(this, indx, left, mid, right)
    INTEGER(INT64), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: indx(:)
    !! positions in `this`, three entries are reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! position in `indx` that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position in `indx` that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position in `indx` that gets the largest value
  END SUBROUTINE ArgMedian_Int64

  MODULE PURE SUBROUTINE ArgMedian_Real32(this, indx, left, mid, right)
    REAL(REAL32), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: indx(:)
    !! positions in `this`, three entries are reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! position in `indx` that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position in `indx` that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position in `indx` that gets the largest value
  END SUBROUTINE ArgMedian_Real32

  MODULE PURE SUBROUTINE ArgMedian_Real64(this, indx, left, mid, right)
    REAL(REAL64), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: indx(:)
    !! positions in `this`, three entries are reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! position in `indx` that gets the smallest value
    INTEGER(I4B), INTENT(IN) :: mid
    !! position in `indx` that gets the median value
    INTEGER(I4B), INTENT(IN) :: right
    !! position in `indx` that gets the largest value
  END SUBROUTINE ArgMedian_Real64
END INTERFACE ArgMedian

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE MedianUtility
