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
! date: 2022-09-05
! summary: Insert an entry into a vector or remove one from it.
!
! This module has two generic functions.
!
! - `Push(vec, pos, value)` returns a copy of `vec` with `value`
!   inserted at position `pos`. The result has `SIZE(vec) + 1` entries.
! - `Pop(vec, pos)` returns a copy of `vec` without the entry at
!   position `pos`. The result has `MAX(SIZE(vec) - 1, 0)` entries.
!
! Neither function changes `vec`. Both work on integer vectors of kind
! `INT8`, `INT16`, `INT32` and `INT64`. Both also work on real vectors of
! kind `REAL32` and `REAL64`.

MODULE PushPopUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: Push
PUBLIC :: Pop

!----------------------------------------------------------------------------
!                                                                      Push
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-05
! summary: Insert an integer value into an integer vector.
!
! Inserts `value` into the integer vector `vec` and returns the new
! vector. The entries `vec(pos:)` move one place to the right.
!
! The result depends on `pos`.
!
! - If `1 <= pos <= SIZE(vec)`, then `ans(pos) = value`. For
!   `pos = SIZE(vec)`, `value` goes before the last entry.
! - If `pos > SIZE(vec)`, `value` goes at the end.
! - If `pos < 1`, `value` goes at the front.
!
! The function works for `INT8`, `INT16`, `INT32` and `INT64`.
!
! Returns:
!   ans : INTEGER, rank 1 - the new vector, `SIZE(vec) + 1` entries
!
! Formula:
!   $$ ans = [vec_1, \ldots, vec_{pos-1}, value,
!   vec_{pos}, \ldots, vec_n] $$
!
! Examples
!
! - [test 1](|base|Utility/examples/Push_test_1.F90)
!
! See also: [[Pop]]

INTERFACE Push
  MODULE PURE FUNCTION push_int8(vec, pos, value) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of `value` in the result
    INTEGER(INT8), INTENT(IN) :: value
    !! value to insert
    INTEGER(INT8) :: ans(SIZE(vec) + 1)
    !! new vector
  END FUNCTION push_int8

  MODULE PURE FUNCTION push_int16(vec, pos, value) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of `value` in the result
    INTEGER(INT16), INTENT(IN) :: value
    !! value to insert
    INTEGER(INT16) :: ans(SIZE(vec) + 1)
    !! new vector
  END FUNCTION push_int16

  MODULE PURE FUNCTION push_int32(vec, pos, value) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of `value` in the result
    INTEGER(INT32), INTENT(IN) :: value
    !! value to insert
    INTEGER(INT32) :: ans(SIZE(vec) + 1)
    !! new vector
  END FUNCTION push_int32

  MODULE PURE FUNCTION push_int64(vec, pos, value) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of `value` in the result
    INTEGER(INT64), INTENT(IN) :: value
    !! value to insert
    INTEGER(INT64) :: ans(SIZE(vec) + 1)
    !! new vector
  END FUNCTION push_int64
END INTERFACE Push

!----------------------------------------------------------------------------
!                                                                      Push
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-05
! summary: Insert a real value into a real vector.
!
! Inserts `value` into the real vector `vec` and returns the new
! vector. The entries `vec(pos:)` move one place to the right.
!
! The result depends on `pos`.
!
! - If `1 <= pos <= SIZE(vec)`, then `ans(pos) = value`.
! - If `pos > SIZE(vec)`, `value` goes at the end.
! - If `pos < 1`, `value` goes at the front.
!
! The function works for `REAL32` and `REAL64`.
!
! Returns:
!   ans : REAL, rank 1 - the new vector, `SIZE(vec) + 1` entries
!
! Formula:
!   $$ ans = [vec_1, \ldots, vec_{pos-1}, value,
!   vec_{pos}, \ldots, vec_n] $$
!
! Examples
!
! - [test 2](|base|Utility/examples/Push_test_2.F90)
!
! See also: [[Pop]]

INTERFACE Push
  MODULE PURE FUNCTION push_real32(vec, pos, value) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of `value` in the result
    REAL(REAL32), INTENT(IN) :: value
    !! value to insert
    REAL(REAL32) :: ans(SIZE(vec) + 1)
    !! new vector
  END FUNCTION push_real32

  MODULE PURE FUNCTION push_real64(vec, pos, value) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of `value` in the result
    REAL(REAL64), INTENT(IN) :: value
    !! value to insert
    REAL(REAL64) :: ans(SIZE(vec) + 1)
    !! new vector
  END FUNCTION push_real64
END INTERFACE Push

!----------------------------------------------------------------------------
!                                                                       Pop
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-05
! summary: Remove an entry from an integer vector.
!
! Removes the entry `vec(pos)` from the integer vector `vec` and
! returns the new vector. The entries `vec(pos+1:)` move one place to
! the left.
!
! The result depends on `pos`.
!
! - If `pos > SIZE(vec)`, it removes the last entry.
! - If `pos < 1`, it removes the first entry.
! - If `SIZE(vec) <= 1`, the result is an empty vector.
!
! The function works for `INT8`, `INT16`, `INT32` and `INT64`.
!
! Returns:
!   ans : INTEGER, rank 1 - the new vector, `MAX(SIZE(vec)-1, 0)` entries
!
! Formula:
!   $$ ans = [vec_1, \ldots, vec_{pos-1}, vec_{pos+1}, \ldots, vec_n] $$
!
! Examples
!
! - [test 1](|base|Utility/examples/Pop_test_1.F90)
!
! See also: [[Push]]

INTERFACE Pop
  MODULE PURE FUNCTION Pop_int8(vec, pos) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of the entry to remove
    INTEGER(INT8) :: ans(MAX(SIZE(vec) - 1, 0))
    !! new vector
  END FUNCTION Pop_int8

  MODULE PURE FUNCTION Pop_int16(vec, pos) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of the entry to remove
    INTEGER(INT16) :: ans(MAX(SIZE(vec) - 1, 0))
    !! new vector
  END FUNCTION Pop_int16

  MODULE PURE FUNCTION Pop_int32(vec, pos) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of the entry to remove
    INTEGER(INT32) :: ans(MAX(SIZE(vec) - 1, 0))
    !! new vector
  END FUNCTION Pop_int32

  MODULE PURE FUNCTION Pop_int64(vec, pos) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of the entry to remove
    INTEGER(INT64) :: ans(MAX(SIZE(vec) - 1, 0))
    !! new vector
  END FUNCTION Pop_int64
END INTERFACE Pop

!----------------------------------------------------------------------------
!                                                                       Pop
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-05
! summary: Remove an entry from a real vector.
!
! Removes the entry `vec(pos)` from the real vector `vec` and returns
! the new vector. The entries `vec(pos+1:)` move one place to the left.
!
! The result depends on `pos`.
!
! - If `pos > SIZE(vec)`, it removes the last entry.
! - If `pos < 1`, it removes the first entry.
! - If `SIZE(vec) <= 1`, the result is an empty vector.
!
! The function works for `REAL32` and `REAL64`.
!
! Returns:
!   ans : REAL, rank 1 - the new vector, `MAX(SIZE(vec)-1, 0)` entries
!
! Formula:
!   $$ ans = [vec_1, \ldots, vec_{pos-1}, vec_{pos+1}, \ldots, vec_n] $$
!
! Examples
!
! - [test 2](|base|Utility/examples/Pop_test_2.F90)
!
! See also: [[Push]]

INTERFACE Pop
  MODULE PURE FUNCTION Pop_real32(vec, pos) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of the entry to remove
    REAL(REAL32) :: ans(MAX(SIZE(vec) - 1, 0))
    !! new vector
  END FUNCTION Pop_real32

  MODULE PURE FUNCTION Pop_real64(vec, pos) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: vec(:)
    !! input vector, it is not changed
    INTEGER(I4B), INTENT(IN) :: pos
    !! position of the entry to remove
    REAL(REAL64) :: ans(MAX(SIZE(vec) - 1, 0))
    !! new vector
  END FUNCTION Pop_real64
END INTERFACE Pop

END MODULE PushPopUtility
