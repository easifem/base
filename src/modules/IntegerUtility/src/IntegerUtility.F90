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
! date: 2021-11-11
! summary: Utility routines for integer vectors and multi-indices.
!
! This module has utility routines for integer vectors and
! multi-indices. The public names are:
!
! - `SIZE` counts the multi-indices of a given order.
! - `GetMultiIndices` and `GetMultiIndices_` list the multi-indices of
!   a given order.
! - `OPERATOR(.in.)` tests if a scalar or a set is inside a set.
! - `OPERATOR(.isin.)` tests entry by entry if values are inside a set.
! - `RemoveDuplicates` and `RemoveDuplicates_` remove repeated entries.
! - `Repeat` repeats a vector several times.
! - `GetIndex` finds the position of a value in a vector.
! - `Get` returns entries of a vector by index, by indices or by a
!   section.
! - `GetIntersection` returns the common entries of two vectors.
! - `Get1DIndexFortran` gives the 1D index of an entry of a 2D, 3D or
!   4D array.
!
! Unless stated otherwise, the routines work for `INT8`, `INT16`,
! `INT32` and `INT64`.

MODULE IntegerUtility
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

PUBLIC :: OPERATOR(.in.)
PUBLIC :: OPERATOR(.isin.)
PUBLIC :: RemoveDuplicates
PUBLIC :: RemoveDuplicates_
PUBLIC :: Repeat
PUBLIC :: SIZE
PUBLIC :: GetMultiIndices
PUBLIC :: GetMultiIndices_
PUBLIC :: GetIndex
PUBLIC :: Get
PUBLIC :: GetIntersection
PUBLIC :: Get1DIndexFortran

!----------------------------------------------------------------------------
!                                                           Size@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Number of multi-indices of order n in d+1 entries.
!
! Returns the number of multi-indices of order `n`.
! A multi-index is a tuple of `d+1` non-negative integers.
! This function counts the tuples whose entries add up to `n`.
!
! The result is the number of columns of `GetMultiIndices(n, d)`.
!
! This generic extends the intrinsic `SIZE`. The call `SIZE(array)` still
! works when you use this module.
!
! Changes:
!   - 2026-12-11: The count is exact, for example for `n = 12`, `d = 3`.
!
! Returns:
!   ans : INTEGER(I4B) - number of tuples
!
! Formula:
!   $$ ans = \binom{n+d}{d} $$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/Size_test_1.F90)
! - [test 3](|base|IntegerUtility/examples/Size_test_3.F90)
!   checks larger counts
!
! See also: [[obj_Size2]], [[obj_GetMultiIndices1]]

INTERFACE Size
  MODULE PURE FUNCTION obj_Size1(n, d) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n, d
    !! `n` is the order, the sum of the entries of a tuple, `n >= 0`.
    !! `d + 1` is the number of entries in a tuple, `d >= 0`.
    INTEGER(I4B) :: ans
    !! number of tuples
  END FUNCTION obj_Size1
END INTERFACE Size

!----------------------------------------------------------------------------
!                                                           Size@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Number of multi-indices of order up to n in d+1 entries.
!
! Returns the number of multi-indices of order up to `n`.
! A multi-index is a tuple of `d+1` non-negative integers.
!
! If `upto` is `.TRUE.`, it counts the tuples whose sum is at most `n`.
! If `upto` is `.FALSE.`, it counts the tuples whose sum is exactly `n`.
! The result is then `SIZE(n, d)`.
!
! The result is the number of columns of `GetMultiIndices(n, d, upto)`.
!
! Returns:
!   ans : INTEGER(I4B) - number of tuples
!
! Formula:
!   $$ ans = \sum_{i=0}^{n} \binom{i+d}{d} = \binom{n+d+1}{d+1} $$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/Size_test_2.F90)
!
! See also: [[obj_Size1]], [[obj_GetMultiIndices2]]

INTERFACE Size
  MODULE PURE FUNCTION obj_Size2(n, d, upto) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n, d
    !! `n` is the highest order, `n >= 0`.
    !! `d + 1` is the number of entries in a tuple, `d >= 0`.
    LOGICAL(LGT), INTENT(IN) :: upto
    !! if `.TRUE.`, orders `0` to `n`; if `.FALSE.`, order `n` only
    INTEGER(I4B) :: ans
    !! number of tuples
  END FUNCTION obj_Size2
END INTERFACE Size

!----------------------------------------------------------------------------
!                                                         GetIndices@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Multi-indices of order n in d+1 entries.
!
! Returns multi-indices of order `n` as the columns of a matrix.
! A multi-index is a tuple of `d+1` non-negative integers.
! The entries of each tuple add up to `n`. Each column of `ans` is one
! tuple.
!
! The columns are in increasing lexicographic order. For `n = 2` and
! `d = 1`, the columns are `(0, 2)`, `(1, 1)` and `(2, 0)`.
!
! For `d = 0`, the only tuple is `[n]`.
!
! @note
! `d` must not be negative. The routine does not check this.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, rank(2) - multi-indices,
!     `SHAPE(ans) = [d+1, SIZE(n, d)]`
!
! Formula:
!   $$ ans = \{ \alpha \in \mathbb{N}_0^{d+1} :
!     \sum_{k=1}^{d+1} \alpha_k = n \} $$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/GetMultiIndices_test_1.F90)
! - [test 3](|base|IntegerUtility/examples/GetMultiIndices_test_3.F90)
!   shows a large order
!
! See also: [[obj_GetMultiIndices1_]], [[obj_Size1]]

INTERFACE GetMultiIndices
  MODULE RECURSIVE PURE FUNCTION obj_GetMultiIndices1(n, d) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n, d
    !! `n` is the order, the sum of the entries of a tuple, `n >= 0`.
    !! `d + 1` is the number of entries in a tuple, `d >= 0`.
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! multi-indices, one tuple in each column
  END FUNCTION obj_GetMultiIndices1
END INTERFACE GetMultiIndices

!----------------------------------------------------------------------------
!                                                         GetIndices@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Multi-indices of order n in d+1 entries, without allocation.
!
! Writes multi-indices of order `n` into a preallocated matrix `ans`.
! It does not allocate `ans`.
!
! It gives the same columns as `GetMultiIndices(n, d)`.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! @note
! `ans` needs at least `d+1` rows and `ncol` columns. The routine does
! not check this. Use `SIZE(n, d)` to get `ncol` before the call.
! @endnote
!
! Formula:
!   $$ ans(:, 1{:}ncol) = \{ \alpha \in \mathbb{N}_0^{d+1} :
!     \sum_{k=1}^{d+1} \alpha_k = n \} $$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/GetMultiIndices__test_1.F90)
!
! See also: [[obj_GetMultiIndices1]], [[obj_GetMultiIndices2_]]

INTERFACE GetMultiIndices_
  MODULE RECURSIVE PURE SUBROUTINE obj_GetMultiIndices1_(n, d, ans, &
                                                         nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n, d
    !! `n` is the order, the sum of the entries of a tuple, `n >= 0`.
    !! `d + 1` is the number of entries in a tuple, `d >= 0`.
    INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
    !! multi-indices, written to `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, `nrow = d+1`.
    !! `ncol` is the number of columns written, `SIZE(n, d)`.
  END SUBROUTINE obj_GetMultiIndices1_
END INTERFACE GetMultiIndices_

!----------------------------------------------------------------------------
!                                                         GetIndices@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Multi-indices of order up to n in d+1 entries.
!
! Returns multi-indices of order up to `n` as the columns of a matrix.
! A multi-index is a tuple of `d+1` non-negative integers.
! Each column of `ans` is one tuple.
!
! If `upto` is `.TRUE.`, the columns hold all tuples whose sum is at
! most `n`. The order `0` columns come first, then order `1`, and so on
! up to order `n`. Inside one order, the columns follow
! `GetMultiIndices(i, d)`.
!
! If `upto` is `.FALSE.`, the result equals `GetMultiIndices(n, d)`.
!
! For `d = 0`, each tuple has one entry.
!
! @note
! `d` must not be negative. The routine does not check this.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, rank(2) - multi-indices,
!     `SHAPE(ans) = [d+1, SIZE(n, d, upto)]`
!
! Formula:
!   $$ ans = \{ \alpha \in \mathbb{N}_0^{d+1} :
!     \sum_{k=1}^{d+1} \alpha_k \le n \} $$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/GetMultiIndices_test_2.F90)
!
! See also: [[obj_GetMultiIndices2_]], [[obj_Size2]]

INTERFACE GetMultiIndices
  MODULE RECURSIVE PURE FUNCTION obj_GetMultiIndices2(n, d, upto) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n, d
    !! `n` is the highest order, `n >= 0`.
    !! `d + 1` is the number of entries in a tuple, `d >= 0`.
    LOGICAL(LGT), INTENT(IN) :: upto
    !! if `.TRUE.`, orders `0` to `n`; if `.FALSE.`, order `n` only
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! multi-indices, one tuple in each column
  END FUNCTION obj_GetMultiIndices2
END INTERFACE GetMultiIndices

!----------------------------------------------------------------------------
!                                                         GetIndices@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-09-04
! summary: Multi-indices of order up to n, without allocation.
!
! Writes multi-indices into a preallocated matrix `ans`.
! It does not allocate `ans`.
!
! It gives the same columns as `GetMultiIndices(n, d, upto)`.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! If `upto` is `.TRUE.`, the columns hold all tuples of order `0` to
! `n`. If `upto` is `.FALSE.`, they hold the tuples of order `n` only.
!
! @note
! `ans` needs at least `d+1` rows and `ncol` columns. The routine does
! not check this. Use `SIZE(n, d, upto)` to get `ncol` before the call.
! @endnote
!
! Formula:
!   $$ ans(:, 1{:}ncol) = \{ \alpha \in \mathbb{N}_0^{d+1} :
!     \sum_{k=1}^{d+1} \alpha_k \le n \} $$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/GetMultiIndices__test_2.F90)
!
! See also: [[obj_GetMultiIndices2]], [[obj_GetMultiIndices1_]]

INTERFACE GetMultiIndices_
  MODULE RECURSIVE PURE SUBROUTINE obj_GetMultiIndices2_(n, d, upto, ans, &
                                                         nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: n, d
    !! `n` is the highest order, `n >= 0`.
    !! `d + 1` is the number of entries in a tuple, `d >= 0`.
    LOGICAL(LGT), INTENT(IN) :: upto
    !! if `.TRUE.`, orders `0` to `n`; if `.FALSE.`, order `n` only
    INTEGER(I4B), INTENT(INOUT) :: ans(:, :)
    !! multi-indices, written to `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, `nrow = d+1`.
    !! `ncol` is the number of columns written, `SIZE(n, d, upto)`.
  END SUBROUTINE obj_GetMultiIndices2_
END INTERFACE GetMultiIndices_

!----------------------------------------------------------------------------
!                                             Operator(.in.)@IntegerMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-11
! summary: Returns true if an integer set is a subset of another set.
!
! Tests if every entry of a vector is an entry of another vector.
! The result is `.TRUE.` if each entry of `a` equals some entry of `b`.
!
! - The order of the entries does not matter.
! - `a` may repeat entries, so `SIZE(a)` can exceed `SIZE(b)`.
! - If `a` is empty, the result is `.TRUE.`.
!
! The procedures `in_1a` to `in_1d` cover `INT8`, `INT16`, `INT32` and
! `INT64`. `a` and `b` must have the same kind.
!
! @note
! Defined binary operators have the lowest precedence. Write
! `.NOT. (a .in. b)` with parentheses.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if every entry of `a` is in `b`
!
! Formula:
!   $$ ans = ( a_i \in b \quad \forall i ) $$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/In_test_1.F90)
!
! See also: [[isin_1a]], [[in_2a]]

INTERFACE OPERATOR(.in.)
  MODULE PURE FUNCTION in_1a(a, b) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT8), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if every entry of `a` is an entry of `b`
  END FUNCTION in_1a

  MODULE PURE FUNCTION in_1b(a, b) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT16), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if every entry of `a` is an entry of `b`
  END FUNCTION in_1b

  MODULE PURE FUNCTION in_1c(a, b) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT32), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if every entry of `a` is an entry of `b`
  END FUNCTION in_1c

  MODULE PURE FUNCTION in_1d(a, b) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT64), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if every entry of `a` is an entry of `b`
  END FUNCTION in_1d
END INTERFACE OPERATOR(.in.)

!----------------------------------------------------------------------------
!                                           Operator(.isin.)@IntegerMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-11
! summary: Entrywise test if the entries of a vector are inside a set.
!
! Tests each entry of a vector against a set of integers.
! The result has one logical value for each entry of `a`.
!
! `ans(i)` is `.TRUE.` if `a(i)` equals at least one entry of `b`.
! Otherwise `ans(i)` is `.FALSE.`.
!
! The procedures `isin_1a` to `isin_1d` cover `INT8`, `INT16`, `INT32`
! and `INT64`. `a` and `b` must have the same kind.
!
! To test if `a` is a subset of `b`, use `ALL(a .isin. b)`.
!
! Returns:
!   ans : LOGICAL(LGT), rank(1) - entrywise result, `SIZE(ans) = SIZE(a)`
!
! Formula:
!   $$ ans_i = ( a_i \in b ) $$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/IsIn_test_1.F90)
!
! See also: [[in_1a]]

INTERFACE OPERATOR(.isin.)
  MODULE PURE FUNCTION isin_1a(a, b) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT8), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans(SIZE(a))
    !! `ans(i)` is `.TRUE.` if `a(i)` is an entry of `b`
  END FUNCTION isin_1a

  MODULE PURE FUNCTION isin_1b(a, b) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT16), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans(SIZE(a))
    !! `ans(i)` is `.TRUE.` if `a(i)` is an entry of `b`
  END FUNCTION isin_1b

  MODULE PURE FUNCTION isin_1c(a, b) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT32), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans(SIZE(a))
    !! `ans(i)` is `.TRUE.` if `a(i)` is an entry of `b`
  END FUNCTION isin_1c

  MODULE PURE FUNCTION isin_1d(a, b) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: a(:)
    !! entries to test
    INTEGER(INT64), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans(SIZE(a))
    !! `ans(i)` is `.TRUE.` if `a(i)` is an entry of `b`
  END FUNCTION isin_1d
END INTERFACE OPERATOR(.isin.)

!----------------------------------------------------------------------------
!                                             Operator(.in.)@IntegerMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-11
! summary: Returns true if an integer is an entry of a vector.
!
! Tests if an integer is an entry of a vector.
! The result is `.TRUE.` if `a` equals at least one entry of `b`.
!
! The procedures `in_2a` to `in_2d` cover `INT8`, `INT16`, `INT32` and
! `INT64`. `a` and `b` must have the same kind.
!
! @note
! Defined binary operators have the lowest precedence. Write
! `.NOT. (a .in. b)` with parentheses.
! @endnote
!
! If `b` is empty, the result is `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `a` is in `b`
!
! Formula:
!   $$ ans = ( a \in b ) $$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/In_test_2.F90)
!
! See also: [[in_1a]], [[in_1b]], [[in_1c]], [[in_1d]]

INTERFACE OPERATOR(.in.)
  MODULE PURE FUNCTION in_2a(a, b) RESULT(Ans)
    INTEGER(INT8), INTENT(IN) :: a
    !! value to look for
    INTEGER(INT8), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `a` is an entry of `b`
  END FUNCTION in_2a

  MODULE PURE FUNCTION in_2b(a, b) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: a
    !! value to look for
    INTEGER(INT16), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `a` is an entry of `b`
  END FUNCTION in_2b

  MODULE PURE FUNCTION in_2c(a, b) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: a
    !! value to look for
    INTEGER(INT32), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `a` is an entry of `b`
  END FUNCTION in_2c

  MODULE PURE FUNCTION in_2d(a, b) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: a
    !! value to look for
    INTEGER(INT64), INTENT(IN) :: b(:)
    !! vector of integers to search in
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `a` is an entry of `b`
  END FUNCTION in_2d
END INTERFACE OPERATOR(.in.)

!----------------------------------------------------------------------------
!                                           Operator(.isin.)@IntegerMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-11
! summary: Returns true if an integer is an entry of a vector.
!
! For a scalar `a`, `a .isin. b` returns one logical value.
! The value is `.TRUE.` if `a` equals at least one entry of `b`.
!
! This is the same as `a .in. b`. The procedures are `in_2a` to `in_2d`.
! They cover `INT8`, `INT16`, `INT32` and `INT64`.
!
! `a` and `b` must have the same kind. If `b` is empty, the result is
! `.FALSE.`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `a` is in `b`
!
! Formula:
!   $$ ans = ( a \in b ) $$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/IsIn_test_2.F90)
!
! See also: [[in_2a]]

INTERFACE OPERATOR(.isin.)
  MODULE PROCEDURE in_2a, in_2b, in_2c, in_2d
END INTERFACE OPERATOR(.isin.)

!----------------------------------------------------------------------------
!                                                           RemoveDuplicates
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-12
! summary: Removes repeated entries from an allocatable integer vector.
!
! Sorts `obj` in increasing order and removes the repeated entries.
! Then it reallocates `obj` to the number of unique entries.
!
! It is available for `INT8`, `INT16`, `INT32` and `INT64` vectors.
!
! If `obj` is not allocated or has at most one entry, it does not change.
! To avoid the reallocation, use `RemoveDuplicates_`.
!
! Formula:
!   $$\mathrm{obj} \leftarrow \mathrm{sort}\left(
!     \mathrm{unique}(\mathrm{obj}) \right)$$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/RemoveDuplicates_test_1.F90)
! - [test 2](|base|IntegerUtility/examples/RemoveDuplicates_test_2.F90)
!
! See also: [[RemoveDuplicates_]]

INTERFACE RemoveDuplicates
  MODULE PURE SUBROUTINE RemoveDuplicates_1a(obj)
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! on entry the input vector, on exit the sorted unique entries
  END SUBROUTINE RemoveDuplicates_1a

  MODULE PURE SUBROUTINE RemoveDuplicates_1b(obj)
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! on entry the input vector, on exit the sorted unique entries
  END SUBROUTINE RemoveDuplicates_1b

  MODULE PURE SUBROUTINE RemoveDuplicates_1c(obj)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! on entry the input vector, on exit the sorted unique entries
  END SUBROUTINE RemoveDuplicates_1c

  MODULE PURE SUBROUTINE RemoveDuplicates_1d(obj)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! on entry the input vector, on exit the sorted unique entries
  END SUBROUTINE RemoveDuplicates_1d
END INTERFACE RemoveDuplicates

!----------------------------------------------------------------------------
!                                                           RemoveDuplicate_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-12
! summary: Removes repeated entries from an integer vector, no allocation.
!
! Moves the unique entries of `obj` to `obj(1:tsize)` in increasing
! order. It does not reallocate `obj`.
!
! If `isSorted` is `.FALSE.`, it sorts `obj` first.
!
! If `isSorted` is `.TRUE.`, it skips the sorting and removes only
! repeated entries that are next to each other.
!
! @warning
! If `isSorted` is `.TRUE.`, you must sort `obj` before the call. The
! routine does not check this. For `[3, 3, 1, 3]` the result is
! `obj(1:tsize) = [3, 1, 3]`.
! @endwarning
!
! The routine sets the entries `obj(tsize+1:)` to zero. If
! `SIZE(obj) <= 1`, `obj` does not change and `tsize = SIZE(obj)`.
!
! It is available for `INT8`, `INT16`, `INT32` and `INT64` vectors.
!
! Formula:
!   $$\mathrm{obj}(1{:}\mathrm{tsize}) = \mathrm{sort}\left(
!     \mathrm{unique}(\mathrm{obj}) \right)$$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/RemoveDuplicates__test_1.F90)
!
! See also: [[RemoveDuplicates]]

INTERFACE RemoveDuplicates_
  MODULE PURE SUBROUTINE RemoveDuplicates_1a_(obj, tsize, isSorted)
    INTEGER(INT8), INTENT(INOUT) :: obj(:)
    !! on exit `obj(1:tsize)` has the unique entries in increasing order
    LOGICAL(LGT), INTENT(IN) :: isSorted
    !! set to `.TRUE.` if `obj` is already sorted
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of unique entries
  END SUBROUTINE RemoveDuplicates_1a_

  MODULE PURE SUBROUTINE RemoveDuplicates_1b_(obj, tsize, isSorted)
    INTEGER(INT16), INTENT(INOUT) :: obj(:)
    !! on exit `obj(1:tsize)` has the unique entries in increasing order
    LOGICAL(LGT), INTENT(IN) :: isSorted
    !! set to `.TRUE.` if `obj` is already sorted
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of unique entries
  END SUBROUTINE RemoveDuplicates_1b_

  MODULE PURE SUBROUTINE RemoveDuplicates_1c_(obj, tsize, isSorted)
    INTEGER(INT32), INTENT(INOUT) :: obj(:)
    !! on exit `obj(1:tsize)` has the unique entries in increasing order
    LOGICAL(LGT), INTENT(IN) :: isSorted
    !! set to `.TRUE.` if `obj` is already sorted
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of unique entries
  END SUBROUTINE RemoveDuplicates_1c_

  MODULE PURE SUBROUTINE RemoveDuplicates_1d_(obj, tsize, isSorted)
    INTEGER(INT64), INTENT(INOUT) :: obj(:)
    !! on exit `obj(1:tsize)` has the unique entries in increasing order
    LOGICAL(LGT), INTENT(IN) :: isSorted
    !! set to `.TRUE.` if `obj` is already sorted
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of unique entries
  END SUBROUTINE RemoveDuplicates_1d_
END INTERFACE RemoveDuplicates_

!----------------------------------------------------------------------------
!                                                                    Repeat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Repeats an integer vector several times.
!
! Returns `val` repeated `rtimes` times, as `[val, val, ..., val]`.
! The result has the same kind as `val`.
!
! If `rtimes <= 0`, the result is an empty vector.
!
! This generic extends the intrinsic `REPEAT`. `REPEAT(string, n)`
! still works when you use this module.
!
! It is available for `INT8`, `INT16`, `INT32` and `INT64` vectors.
!
! Returns:
!   ans : INTEGER, rank(1) - repeated vector,
!     `SIZE(ans) = SIZE(val) * MAX(rtimes, 0)`
!
! Formula:
!   $$\mathrm{ans}_{(r-1)m + i} = \mathrm{val}_i, \quad
!     i = 1, \ldots, m, \quad r = 1, \ldots, \mathrm{rtimes},
!     \quad m = \mathrm{SIZE}(\mathrm{val})$$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/Repeat_test_1.F90)
!
! See also: [[Repeat_1e]]

INTERFACE Repeat
  MODULE PURE FUNCTION Repeat_1a(val, rtimes) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:)
    !! vector to repeat
    INTEGER(I4B), INTENT(IN) :: rtimes
    !! number of copies
    INTEGER(INT8) :: ans(SIZE(Val) * rtimes)
    !! repeated vector
  END FUNCTION Repeat_1a

  MODULE PURE FUNCTION Repeat_1b(Val, rtimes) RESULT(Ans)
    INTEGER(INT16), INTENT(IN) :: Val(:)
    !! vector to repeat
    INTEGER(I4B), INTENT(IN) :: rtimes
    !! number of copies
    INTEGER(INT16) :: Ans(SIZE(Val) * rtimes)
    !! repeated vector
  END FUNCTION Repeat_1b

  MODULE PURE FUNCTION Repeat_1c(Val, rtimes) RESULT(Ans)
    INTEGER(INT32), INTENT(IN) :: Val(:)
    !! vector to repeat
    INTEGER(I4B), INTENT(IN) :: rtimes
    !! number of copies
    INTEGER(INT32) :: Ans(SIZE(Val) * rtimes)
    !! repeated vector
  END FUNCTION Repeat_1c

  MODULE PURE FUNCTION Repeat_1d(Val, rtimes) RESULT(Ans)
    INTEGER(INT64), INTENT(IN) :: Val(:)
    !! vector to repeat
    INTEGER(I4B), INTENT(IN) :: rtimes
    !! number of copies
    INTEGER(INT64) :: Ans(SIZE(Val) * rtimes)
    !! repeated vector
  END FUNCTION Repeat_1d
END INTERFACE Repeat

!----------------------------------------------------------------------------
!                                                                    Repeat
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Repeats a real vector several times.
!
! Returns `val` repeated `rtimes` times, as `[val, val, ..., val]`.
! The result has the same kind as `val`.
!
! If `rtimes <= 0`, the result is an empty vector.
!
! It is available for `REAL32` and `REAL64` vectors.
!
! Returns:
!   ans : REAL, rank(1) - repeated vector,
!     `SIZE(ans) = SIZE(val) * MAX(rtimes, 0)`
!
! Formula:
!   $$\mathrm{ans}_{(r-1)m + i} = \mathrm{val}_i, \quad
!     i = 1, \ldots, m, \quad r = 1, \ldots, \mathrm{rtimes},
!     \quad m = \mathrm{SIZE}(\mathrm{val})$$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/Repeat_test_2.F90)
!
! See also: [[Repeat_1a]]

INTERFACE Repeat
  MODULE PURE FUNCTION Repeat_1e(Val, rtimes) RESULT(Ans)
    REAL(REAL32), INTENT(IN) :: Val(:)
    !! vector to repeat
    INTEGER(I4B), INTENT(IN) :: rtimes
    !! number of copies
    REAL(REAL32) :: Ans(SIZE(Val) * rtimes)
    !! repeated vector
  END FUNCTION Repeat_1e

  MODULE PURE FUNCTION Repeat_1f(Val, rtimes) RESULT(Ans)
    REAL(REAL64), INTENT(IN) :: Val(:)
    !! vector to repeat
    INTEGER(I4B), INTENT(IN) :: rtimes
    !! number of copies
    REAL(REAL64) :: Ans(SIZE(Val) * rtimes)
    !! repeated vector
  END FUNCTION Repeat_1f
END INTERFACE Repeat

!----------------------------------------------------------------------------
!                                                         getIndex@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Index of a value in an integer vector.
!
! Returns the index of the first entry of `obj` that equals `val`.
! If `val` is not in `obj`, it returns zero.
!
! It is available only for `INTEGER(I4B)`. For one value it gives the
! same result as the vector version `GetIndex(obj, [val])`.
!
! Returns:
!   ans : INTEGER(I4B) - index in `obj`, or zero if not found
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \min \{ i : \mathrm{obj}_i = \mathrm{val} \},
!       & \text{if val is in obj} \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/GetIndex_test_1.F90)
!
! See also: [[GetIndex2]]

INTERFACE GetIndex
  MODULE PURE FUNCTION GetIndex1(obj, val) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: obj(:)
    !! vector to search
    INTEGER(I4B), INTENT(IN) :: val
    !! value to find
    INTEGER(I4B) :: ans
    !! index in `obj`, or zero if `val` is not found
  END FUNCTION GetIndex1
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                         getIndex@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Indices of several values in an integer vector.
!
! Returns, for each `val(j)`, the first index `i` with
! `obj(i) .EQ. val(j)` as `ans(j)`.
! If `val(j)` is not in `obj`, `ans(j)` is zero.
!
! It is available only for `INTEGER(I4B)`.
!
! Returns:
!   ans : INTEGER(I4B), ALLOCATABLE, rank(1) - indices in `obj`,
!     `SIZE(ans) = SIZE(val)`
!
! Formula:
!   $$\mathrm{ans}_j = \begin{cases}
!     \min \{ i : \mathrm{obj}_i = \mathrm{val}_j \}, &
!       \text{if } \mathrm{val}_j \in \mathrm{obj} \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/GetIndex_test_2.F90)
!
! See also: [[GetIndex1]]

INTERFACE GetIndex
  MODULE PURE FUNCTION GetIndex2(obj, Val) RESULT(Ans)
    INTEGER(I4B), INTENT(IN) :: obj(:)
    !! vector to search
    INTEGER(I4B), INTENT(IN) :: Val(:)
    !! values to find
    INTEGER(I4B), ALLOCATABLE :: Ans(:)
    !! indices in `obj`, zero for a value that is not found
  END FUNCTION GetIndex2
END INTERFACE GetIndex

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Returns one entry of an integer vector.
!
! Returns the entry `val(indx)`.
! If `indx` is outside `1:SIZE(val)`, it returns zero.
!
! It is available for `INT8`, `INT16`, `INT32` and `INT64` vectors.
!
! Returns:
!   ans : INTEGER - the entry, same kind as `val`
!
! Formula:
!   $$\mathrm{ans} = \begin{cases}
!     \mathrm{val}_{\mathrm{indx}}, &
!       \text{if } 1 \le \mathrm{indx} \le \mathrm{SIZE}(\mathrm{val}) \\
!     0, & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/Get_test_1.F90)
!
! See also: [[Get2_Int32]], [[Get3_Int32]]

INTERFACE Get
  MODULE PURE FUNCTION Get1_Int8(val, indx) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry
    INTEGER(INT8) :: ans
    !! the entry `val(indx)`, or zero if `indx` is out of range
  END FUNCTION Get1_Int8

  MODULE PURE FUNCTION Get1_Int16(val, indx) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry
    INTEGER(INT16) :: ans
    !! the entry `val(indx)`, or zero if `indx` is out of range
  END FUNCTION Get1_Int16

  MODULE PURE FUNCTION Get1_Int32(val, indx) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry
    INTEGER(INT32) :: ans
    !! the entry `val(indx)`, or zero if `indx` is out of range
  END FUNCTION Get1_Int32

  MODULE PURE FUNCTION Get1_Int64(val, indx) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx
    !! index of the entry
    INTEGER(INT64) :: ans
    !! the entry `val(indx)`, or zero if `indx` is out of range
  END FUNCTION Get1_Int64
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Returns several entries of an integer vector.
!
! Returns the entries `val(indx)`, where `indx` is a vector of indices.
! `indx` may hold the same index more than once.
!
! It is available for `INT8`, `INT16`, `INT32` and `INT64` vectors.
!
! @warning
! Every index must be between 1 and `SIZE(val)`. This is not checked.
! @endwarning
!
! Returns:
!   ans : INTEGER, rank(1) - the entries, same kind as `val`,
!     `SIZE(ans) = SIZE(indx)`
!
! Formula:
!   $$\mathrm{ans}_k = \mathrm{val}_{\mathrm{indx}_k}$$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/Get_test_2.F90)
!
! See also: [[Get1_Int32]], [[Get3_Int32]]

INTERFACE Get
  MODULE PURE FUNCTION Get2_Int8(val, indx) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    INTEGER(INT8) :: ans(SIZE(indx))
    !! the entries `val(indx)`
  END FUNCTION Get2_Int8

  MODULE PURE FUNCTION Get2_Int16(val, indx) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    INTEGER(INT16) :: ans(SIZE(indx))
    !! the entries `val(indx)`
  END FUNCTION Get2_Int16

  MODULE PURE FUNCTION Get2_Int32(val, indx) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    INTEGER(INT32) :: ans(SIZE(indx))
    !! the entries `val(indx)`
  END FUNCTION Get2_Int32

  MODULE PURE FUNCTION Get2_Int64(val, indx) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! indices of the entries
    INTEGER(INT64) :: ans(SIZE(indx))
    !! the entries `val(indx)`
  END FUNCTION Get2_Int64
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-18
! summary: Returns a strided section of an integer vector.
!
! Returns the section `val(istart:iend:stride)`.
!
! The `stride` may be negative. The section may stop before `iend`
! when `iend` is not on the stride.
!
! The result is empty when the section is empty. For example, `istart` is
! greater than `iend` and `stride` is positive.
!
! It is available for `INT8`, `INT16`, `INT32` and `INT64` vectors.
!
! @warning
! `stride` must not be zero, and the section must lie inside `val`.
! The routine checks neither.
! @endwarning
!
! Changes:
!   - 2026-12-12: An empty section always gives an empty result
!
! Returns:
!   ans : INTEGER, rank(1) - the section, same kind as `val`,
!     `SIZE(ans) = MAX(0, (iend - istart + stride) / stride)`
!
! Formula:
!   $$\mathrm{ans}_k = \mathrm{val}_{\mathrm{istart}
!     + (k-1)\,\mathrm{stride}}$$
!
! Examples
!
! - [test 3](|base|IntegerUtility/examples/Get_test_3.F90)
! - [test 4](|base|IntegerUtility/examples/Get_test_4.F90)
!   with empty sections
!
! See also: [[Get1_Int32]], [[Get2_Int32]]

INTERFACE Get
  MODULE PURE FUNCTION Get3_Int8(val, istart, iend, stride) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! `istart` is the first index, `iend` the last index, `stride`
    !! the step between indices
    INTEGER(INT8) :: ans(MAX(0_I4B, (iend - istart + stride) / stride))
    !! the section `val(istart:iend:stride)`
  END FUNCTION Get3_Int8

  MODULE PURE FUNCTION Get3_Int16(val, istart, iend, stride) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! `istart` is the first index, `iend` the last index, `stride`
    !! the step between indices
    INTEGER(INT16) :: ans(MAX(0_I4B, (iend - istart + stride) / stride))
    !! the section `val(istart:iend:stride)`
  END FUNCTION Get3_Int16

  MODULE PURE FUNCTION Get3_Int32(val, istart, iend, stride) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! `istart` is the first index, `iend` the last index, `stride`
    !! the step between indices
    INTEGER(INT32) :: ans(MAX(0_I4B, (iend - istart + stride) / stride))
    !! the section `val(istart:iend:stride)`
  END FUNCTION Get3_Int32

  MODULE PURE FUNCTION Get3_Int64(val, istart, iend, stride) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: val(:)
    !! input vector
    INTEGER(I4B), INTENT(IN) :: istart, iend, stride
    !! `istart` is the first index, `iend` the last index, `stride`
    !! the step between indices
    INTEGER(INT64) :: ans(MAX(0_I4B, (iend - istart + stride) / stride))
    !! the section `val(istart:iend:stride)`
  END FUNCTION Get3_Int64
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                           GetIntersection
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-05-22
! summary: Common entries of two integer vectors.
!
! Writes the entries that are in both `a` and `b` into `c(1:tsize)`.
! The vectors may be in any order.
!
! The routine scans the smaller vector: `a` if `SIZE(a) <= SIZE(b)`,
! otherwise `b`. The vector `c` keeps the order of the scanned vector.
! If the scanned vector repeats an entry, `c` repeats it too.
!
! It is available for `INT8`, `INT16`, `INT32` and `INT64` vectors.
!
! @note
! `c` should have at least `MIN(SIZE(a), SIZE(b))` entries. If it is
! smaller, the routine stores only the first `SIZE(c)` common entries.
! @endnote
!
! Formula:
!   $$c(1{:}\mathrm{tsize}) = \{ x \in s : x \in t \}, \quad
!     (s, t) = \begin{cases}
!       (a, b), & \mathrm{SIZE}(a) \le \mathrm{SIZE}(b) \\
!       (b, a), & \text{otherwise}
!     \end{cases}$$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/GetIntersection_test_1.F90)

INTERFACE GetIntersection
  MODULE PURE SUBROUTINE GetIntersection1(a, b, c, tsize)
    INTEGER(INT8), INTENT(IN) :: a(:), b(:)
    !! the two input vectors
    INTEGER(INT8), INTENT(INOUT) :: c(:)
    !! on exit `c(1:tsize)` has the common entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of common entries written to `c`
  END SUBROUTINE GetIntersection1

  MODULE PURE SUBROUTINE GetIntersection2(a, b, c, tsize)
    INTEGER(INT16), INTENT(IN) :: a(:), b(:)
    !! the two input vectors
    INTEGER(INT16), INTENT(INOUT) :: c(:)
    !! on exit `c(1:tsize)` has the common entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of common entries written to `c`
  END SUBROUTINE GetIntersection2

  MODULE PURE SUBROUTINE GetIntersection3(a, b, c, tsize)
    INTEGER(INT32), INTENT(IN) :: a(:), b(:)
    !! the two input vectors
    INTEGER(INT32), INTENT(INOUT) :: c(:)
    !! on exit `c(1:tsize)` has the common entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of common entries written to `c`
  END SUBROUTINE GetIntersection3

  MODULE PURE SUBROUTINE GetIntersection4(a, b, c, tsize)
    INTEGER(INT64), INTENT(IN) :: a(:), b(:)
    !! the two input vectors
    INTEGER(INT64), INTENT(INOUT) :: c(:)
    !! on exit `c(1:tsize)` has the common entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of common entries written to `c`
  END SUBROUTINE GetIntersection4
END INTERFACE GetIntersection

!----------------------------------------------------------------------------
!                                                         Get1DIndexFortran
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-14
! summary: 1D index of the entry (i, j) of a 2D Fortran array.
!
! Returns the position of `A(i, j)` in the column major storage of
! an array `A(dim1, dim2)`. Fortran stores the first index fastest.
! The result equals the index of `A(i, j)` in `RESHAPE(A, [dim1 * dim2])`.
!
! The formula does not use `dim2`.
!
! @warning
! The routine does not check that the indices lie inside the
! dimensions.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - 1D index
!
! Formula:
!   $$\mathrm{ans} = (j - 1)\,\mathrm{dim1} + i$$
!
! Examples
!
! - [test 1](|base|IntegerUtility/examples/Get1DIndexFortran_test_1.F90)
!
! See also: [[FortranIndex1]], [[Get1DIndexFrom3DFortranIndex]],
! [[Get1DIndexFrom4DFortranIndex]]

INTERFACE Get1DIndexFortran
  MODULE PURE FUNCTION Get1DIndexFrom2DFortranIndex(i, j, dim1, dim2) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! row index, `1 <= i <= dim1`
    INTEGER(I4B), INTENT(IN) :: j
    !! column index, `1 <= j <= dim2`
    INTEGER(I4B), INTENT(IN) :: dim1
    !! first dimension of the array
    INTEGER(I4B), INTENT(IN) :: dim2
    !! second dimension of the array
    INTEGER(I4B) :: ans
    !! 1D index of `A(i, j)`
  END FUNCTION Get1DIndexFrom2DFortranIndex
END INTERFACE Get1DIndexFortran

!----------------------------------------------------------------------------
!                                                         Get1DIndexFortran
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-14
! summary: 1D index of the entry (i, j, k) of a 3D Fortran array.
!
! Returns the position of `A(i, j, k)` in the column major storage
! of an array `A(dim1, dim2, dim3)`. Fortran stores the first index
! fastest.
!
! The formula does not use `dim3`.
!
! @warning
! The routine does not check that the indices lie inside the
! dimensions.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - 1D index
!
! Formula:
!   $$\mathrm{ans} = (k - 1)\,\mathrm{dim1}\,\mathrm{dim2}
!     + (j - 1)\,\mathrm{dim1} + i$$
!
! Examples
!
! - [test 2](|base|IntegerUtility/examples/Get1DIndexFortran_test_2.F90)
!
! See also: [[FortranIndex2]], [[Get1DIndexFrom2DFortranIndex]],
! [[Get1DIndexFrom4DFortranIndex]]

INTERFACE Get1DIndexFortran
  MODULE PURE FUNCTION Get1DIndexFrom3DFortranIndex(i, j, k, dim1, dim2, &
                                                    dim3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! first index, `1 <= i <= dim1`
    INTEGER(I4B), INTENT(IN) :: j
    !! second index, `1 <= j <= dim2`
    INTEGER(I4B), INTENT(IN) :: k
    !! third index, `1 <= k <= dim3`
    INTEGER(I4B), INTENT(IN) :: dim1
    !! first dimension of the array
    INTEGER(I4B), INTENT(IN) :: dim2
    !! second dimension of the array
    INTEGER(I4B), INTENT(IN) :: dim3
    !! third dimension of the array
    INTEGER(I4B) :: ans
    !! 1D index of `A(i, j, k)`
  END FUNCTION Get1DIndexFrom3DFortranIndex
END INTERFACE Get1DIndexFortran

!----------------------------------------------------------------------------
!                                                         Get1DIndexFortran
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-14
! summary: 1D index of the entry (i, j, k, l) of a 4D Fortran array.
!
! Returns the position of `A(i, j, k, l)` in the column major storage
! of an array `A(dim1, dim2, dim3, dim4)`. Fortran stores the first
! index fastest.
!
! The formula does not use `dim4`.
!
! @warning
! The routine does not check that the indices lie inside the
! dimensions.
! @endwarning
!
! Returns:
!   ans : INTEGER(I4B) - 1D index
!
! Formula:
!   $$\mathrm{ans} = (l - 1)\,\mathrm{dim1}\,\mathrm{dim2}\,\mathrm{dim3}
!     + (k - 1)\,\mathrm{dim1}\,\mathrm{dim2}
!     + (j - 1)\,\mathrm{dim1} + i$$
!
! Examples
!
! - [test 3](|base|IntegerUtility/examples/Get1DIndexFortran_test_3.F90)
!
! See also: [[FortranIndex3]], [[Get1DIndexFrom2DFortranIndex]],
! [[Get1DIndexFrom3DFortranIndex]]

INTERFACE Get1DIndexFortran
  MODULE PURE FUNCTION Get1DIndexFrom4DFortranIndex(i, j, k, l, dim1, dim2, &
                                                    dim3, dim4) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: i
    !! first index, `1 <= i <= dim1`
    INTEGER(I4B), INTENT(IN) :: j
    !! second index, `1 <= j <= dim2`
    INTEGER(I4B), INTENT(IN) :: k
    !! third index, `1 <= k <= dim3`
    INTEGER(I4B), INTENT(IN) :: l
    !! fourth index, `1 <= l <= dim4`
    INTEGER(I4B), INTENT(IN) :: dim1
    !! first dimension of the array
    INTEGER(I4B), INTENT(IN) :: dim2
    !! second dimension of the array
    INTEGER(I4B), INTENT(IN) :: dim3
    !! third dimension of the array
    INTEGER(I4B), INTENT(IN) :: dim4
    !! fourth dimension of the array
    INTEGER(I4B) :: ans
    !! 1D index of `A(i, j, k, l)`
  END FUNCTION Get1DIndexFrom4DFortranIndex
END INTERFACE Get1DIndexFortran

END MODULE IntegerUtility
