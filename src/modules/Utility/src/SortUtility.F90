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
! summary: Routines for sorting vectors in ascending order.
!
! Description:
!   This module contains in-place and indirect (argument) sorting
!   routines for vectors. All routines sort in ascending order.
!
!   In-place sorting, `array` is overwritten by the sorted values:
!
!   - `IntroSort(array)`
!   - `HeapSort(array)`
!   - `InsertionSort(array, low, high)`
!   - `QuickSort(vect1, [vect2, [vect3, [vect4,]]] low, high)`
!
!   Indirect sorting, `array` is not changed and `array(arg)` is sorted:
!
!   - `ArgIntroSort(array, arg)`, `arg` is set by the routine
!   - `ArgHeapSort(array, arg)`, `arg` is set by the routine
!   - `ArgInsertionSort(array, arg, low, high)`, `arg` is reordered, it
!     must contain valid indices on entry
!
!   Functions that return a sorted copy or the sort indices, with the
!   name of the algorithm as an optional argument:
!
!   - `Sort(x, name)`
!   - `ArgSort(x, name)`
!
!   The single-vector routines support `INT8`, `INT16`, `INT32`,
!   `INT64`, `REAL32` and `REAL64`. The multi-vector `QuickSort`
!   routines support `INTEGER(I4B)` and `REAL(DFP)` vectors.
!
!   `IntroSort` and `ArgIntroSort` use `Median`/`ArgMedian`
!   (MedianUtility) to choose the pivot and `Partition`/`ArgPartition`
!   (PartitionUtility) to split the vector.
!
!   None of the routines is stable, except `InsertionSort` and
!   `ArgInsertionSort`.
!
!   No routine checks sizes or ranges. `low` and `high` must lie
!   inside the arrays, `arg` must have the size given in each routine
!   and hold valid indices of `array`. Otherwise an array is accessed
!   out of bounds. `Sort` and `ArgSort` always pass consistent sizes.
!
!   No routine supports NaN. Every comparison with a NaN is false, so
!   the routines cannot place it. The result is then not sorted, not
!   even the entries that are not NaN.
!
! Reference:
!
! https://github.com/leonfoks/coretran/blob/master/src/sorting/m_sort.f90

MODULE SortUtility
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: DFP
IMPLICIT NONE
PRIVATE

PUBLIC :: ArgHeapSort
PUBLIC :: HeapSort
PUBLIC :: QuickSort
PUBLIC :: Sort
PUBLIC :: ArgSort
PUBLIC :: InsertionSort
PUBLIC :: ArgInsertionSort
PUBLIC :: IntroSort
PUBLIC :: ArgIntroSort

!----------------------------------------------------------------------------
!                                                           IntroSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Sorts a vector in place by the introsort algorithm.
!
! Sorts `array` in ascending order by the introsort algorithm. The
! vector is changed in place.
!
! Introsort is a quick sort that falls back to other algorithms:
!
! 1. A part with fewer than 16 entries is sorted by [[InsertionSort]].
! 2. A larger part is split around a pivot, the median of its first,
!    middle and last entries. Each side is then sorted the same way.
! 3. When the recursion is deeper than `2 * NINT(LOG(n))`, the
!    remaining part is sorted by [[HeapSort]]. This keeps the cost at
!    $O(n \log n)$ for any input.
!
! The sort is not stable. If `SIZE(array) <= 1`, the vector is
! returned unchanged.
!
! It is available for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32` and
! `REAL64`.
!
! @warning
! NaN is not supported. A real vector that contains a NaN is not sorted
! correctly.
! @endwarning
!
! Formula:
!   $$ array_i \le array_{i+1}, \quad i = 1, \dots, n-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/IntroSort_test_1.F90)
! - [test 2](|base|Utility/examples/IntroSort_test_2.F90)
! - [test 3](|base|Utility/examples/IntroSort_test_3.F90)
!
! See also: [[ArgIntroSort]], [[InsertionSort]], [[HeapSort]]

INTERFACE IntroSort
  MODULE PURE SUBROUTINE IntroSort_Int8(array)
    INTEGER(INT8), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE IntroSort_Int8
  MODULE PURE SUBROUTINE IntroSort_Int16(array)
    INTEGER(INT16), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE IntroSort_Int16
  MODULE PURE SUBROUTINE IntroSort_Int32(array)
    INTEGER(INT32), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE IntroSort_Int32
  MODULE PURE SUBROUTINE IntroSort_Int64(array)
    INTEGER(INT64), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE IntroSort_Int64
  MODULE PURE SUBROUTINE IntroSort_Real32(array)
    REAL(REAL32), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE IntroSort_Real32
  MODULE PURE SUBROUTINE IntroSort_Real64(array)
    REAL(REAL64), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE IntroSort_Real64
END INTERFACE IntroSort

!----------------------------------------------------------------------------
!                                                           ArgIntroSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Indirect sort of a vector by the introsort algorithm.
!
! Computes the indices that sort `array` in ascending order by the
! introsort algorithm. `array` is not changed.
!
! The routine sets `arg = [1, 2, ..., n]` first, then reorders it. It
! ignores the values of `arg` on entry. On exit, `array(arg)` is in
! ascending order.
!
! Here `n` is `SIZE(array)`. If `arg` is longer, the routine sets its
! other entries to 0. If `arg` is shorter, the routine sorts only the
! first `SIZE(arg)` entries of `array`.
!
! Introsort is a quick sort that falls back to other algorithms:
!
! 1. A part with fewer than 16 entries is sorted by
!    [[ArgInsertionSort]].
! 2. A larger part is split around a pivot, the median of its first,
!    middle and last entries. Each side is then sorted the same way.
! 3. When the recursion is deeper than `2 * NINT(LOG(n))`, the
!    remaining part is sorted by [[ArgHeapSort]]. Only this step needs
!    work memory, at most a few vectors of size `n`.
!
! The sort is not stable.
!
! @warning
! NaN is not supported. A real vector that contains a NaN is not sorted
! correctly.
! @endwarning
!
! Changes:
!   - 2026-12-12: the routine sets `arg`, as [[ArgHeapSort]] does
!
! Formula:
!   $$ array(arg_i) \le array(arg_{i+1}), \quad i = 1, \dots, n-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/ArgIntroSort_test_1.F90)
! - [test 2](|base|Utility/examples/ArgIntroSort_test_2.F90)
! - [test 3](|base|Utility/examples/ArgIntroSort_test_3.F90)
! - [test 4](|base|Utility/examples/ArgIntroSort_test_4.F90)
! - [test 5](|base|Utility/examples/ArgIntroSort_test_5.F90)
!   `arg` is not set on entry
!
! See also: [[IntroSort]], [[ArgInsertionSort]], [[ArgHeapSort]]

INTERFACE ArgIntroSort
  MODULE PURE SUBROUTINE ArgIntroSort_Int8(array, arg)
    INTEGER(INT8), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgIntroSort_Int8

  MODULE PURE SUBROUTINE ArgIntroSort_Int16(array, arg)
    INTEGER(INT16), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgIntroSort_Int16

  MODULE PURE SUBROUTINE ArgIntroSort_Int32(array, arg)
    INTEGER(INT32), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgIntroSort_Int32

  MODULE PURE SUBROUTINE ArgIntroSort_Int64(array, arg)
    INTEGER(INT64), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgIntroSort_Int64

  MODULE PURE SUBROUTINE ArgIntroSort_Real32(array, arg)
    REAL(REAL32), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgIntroSort_Real32

  MODULE PURE SUBROUTINE ArgIntroSort_Real64(array, arg)
    REAL(REAL64), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgIntroSort_Real64
END INTERFACE ArgIntroSort

!----------------------------------------------------------------------------
!                                                           InsertionSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Sorts a part of a vector in place by insertion sort.
!
! Sorts `array(low:high)` in ascending order by insertion sort. The
! vector is changed in place. Entries outside `low:high` are not
! changed. If `low >= high`, nothing is done.
!
! The sort is stable. Equal values keep their order.
!
! The cost is $O(m^2)$ for $m = high - low + 1$. Use it for short
! parts only. [[IntroSort]] uses it for parts with fewer than 16
! entries.
!
! @warning
! `low` and `high` are not checked against the bounds of `array`.
!
! NaN is not supported. A real vector that contains a NaN is not sorted
! correctly.
! @endwarning
!
! Formula:
!   $$ array_i \le array_{i+1}, \quad i = low, \dots, high-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/InsertionSort_test_1.F90)
! - [test 2](|base|Utility/examples/InsertionSort_test_2.F90)
!
! See also: [[ArgInsertionSort]], [[IntroSort]]

INTERFACE InsertionSort
  MODULE PURE SUBROUTINE InsertionSort_Int8(array, low, high)
    INTEGER(INT8), INTENT(INOUT) :: array(:)
    !! vector, `array(low:high)` is sorted
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of the part to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of the part to sort
  END SUBROUTINE InsertionSort_Int8
  MODULE PURE SUBROUTINE InsertionSort_Int16(array, low, high)
    INTEGER(INT16), INTENT(INOUT) :: array(:)
    !! vector, `array(low:high)` is sorted
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of the part to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of the part to sort
  END SUBROUTINE InsertionSort_Int16
  MODULE PURE SUBROUTINE InsertionSort_Int32(array, low, high)
    INTEGER(INT32), INTENT(INOUT) :: array(:)
    !! vector, `array(low:high)` is sorted
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of the part to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of the part to sort
  END SUBROUTINE InsertionSort_Int32
  MODULE PURE SUBROUTINE InsertionSort_Int64(array, low, high)
    INTEGER(INT64), INTENT(INOUT) :: array(:)
    !! vector, `array(low:high)` is sorted
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of the part to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of the part to sort
  END SUBROUTINE InsertionSort_Int64
  MODULE PURE SUBROUTINE InsertionSort_Real32(array, low, high)
    REAL(REAL32), INTENT(INOUT) :: array(:)
    !! vector, `array(low:high)` is sorted
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of the part to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of the part to sort
  END SUBROUTINE InsertionSort_Real32
  MODULE PURE SUBROUTINE InsertionSort_Real64(array, low, high)
    REAL(REAL64), INTENT(INOUT) :: array(:)
    !! vector, `array(low:high)` is sorted
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of the part to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of the part to sort
  END SUBROUTINE InsertionSort_Real64
END INTERFACE InsertionSort

!----------------------------------------------------------------------------
!                                                           ArgInsertionSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Indirect insertion sort of a part of a vector.
!
! Reorders `arg(low:high)` so that `array(arg(low:high))` is in
! ascending order, using insertion sort. `array` and the entries of
! `arg` outside `low:high` are not changed.
!
! The routine does not set `arg`, unlike [[ArgIntroSort]] and
! [[ArgHeapSort]]. On entry it must hold valid indices of `array`,
! normally `arg = [1, ..., SIZE(array)]`.
!
! The sort is stable. Indices of equal values keep their order. If
! `low >= high`, nothing is done.
!
! The cost is $O(m^2)$ for $m = high - low + 1$. Use it for short
! parts only.
!
! @warning
! `low` and `high` are not checked against the bounds of `arg`.
!
! NaN is not supported. A real vector that contains a NaN is not sorted
! correctly.
! @endwarning
!
! Formula:
!   $$ array(arg_i) \le array(arg_{i+1}), \quad i = low, \dots, high-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/ArgInsertionSort_test_1.F90)
! - [test 2](|base|Utility/examples/ArgInsertionSort_test_2.F90)
!
! See also: [[InsertionSort]], [[ArgIntroSort]]

INTERFACE ArgInsertionSort
  MODULE PURE SUBROUTINE ArgInsertionSort_Int8(array, arg, low, high)
    INTEGER(INT8), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(INOUT) :: arg(:)
    !! indices of `array`, reordered in `low:high`
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of `arg` to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of `arg` to sort
  END SUBROUTINE ArgInsertionSort_Int8

  MODULE PURE SUBROUTINE ArgInsertionSort_Int16(array, arg, low, high)
    INTEGER(INT16), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(INOUT) :: arg(:)
    !! indices of `array`, reordered in `low:high`
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of `arg` to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of `arg` to sort
  END SUBROUTINE ArgInsertionSort_Int16

  MODULE PURE SUBROUTINE ArgInsertionSort_Int32(array, arg, low, high)
    INTEGER(INT32), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(INOUT) :: arg(:)
    !! indices of `array`, reordered in `low:high`
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of `arg` to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of `arg` to sort
  END SUBROUTINE ArgInsertionSort_Int32

  MODULE PURE SUBROUTINE ArgInsertionSort_Int64(array, arg, low, high)
    INTEGER(INT64), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(INOUT) :: arg(:)
    !! indices of `array`, reordered in `low:high`
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of `arg` to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of `arg` to sort
  END SUBROUTINE ArgInsertionSort_Int64

  MODULE PURE SUBROUTINE ArgInsertionSort_Real32(array, arg, low, high)
    REAL(REAL32), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(INOUT) :: arg(:)
    !! indices of `array`, reordered in `low:high`
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of `arg` to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of `arg` to sort
  END SUBROUTINE ArgInsertionSort_Real32

  MODULE PURE SUBROUTINE ArgInsertionSort_Real64(array, arg, low, high)
    REAL(REAL64), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(INOUT) :: arg(:)
    !! indices of `array`, reordered in `low:high`
    INTEGER(I4B), INTENT(IN) :: low
    !! first index of `arg` to sort
    INTEGER(I4B), INTENT(IN) :: high
    !! last index of `arg` to sort
  END SUBROUTINE ArgInsertionSort_Real64
END INTERFACE ArgInsertionSort

!----------------------------------------------------------------------------
!                                                              HeapSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sorts a vector in place by heap sort.
!
! Sorts `array` in ascending order by heap sort. The vector is changed
! in place and no extra memory is used.
!
! The cost is $O(n \log n)$ for any input. The sort is not stable. A
! vector with `SIZE(array) <= 1` is returned unchanged.
!
! It is available for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32` and
! `REAL64`.
!
! @warning
! NaN is not supported. A real vector that contains a NaN is not sorted
! correctly.
! @endwarning
!
! Formula:
!   $$ array_i \le array_{i+1}, \quad i = 1, \dots, n-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/HeapSort_test_1.F90)
! - [test 2](|base|Utility/examples/HeapSort_test_2.F90)
!
! See also: [[ArgHeapSort]], [[IntroSort]]

INTERFACE HeapSort
  MODULE PURE SUBROUTINE HeapSort_Int8(array)
    INTEGER(INT8), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE HeapSort_Int8
  MODULE PURE SUBROUTINE HeapSort_Int16(array)
    INTEGER(INT16), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE HeapSort_Int16
  MODULE PURE SUBROUTINE HeapSort_Int32(array)
    INTEGER(INT32), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE HeapSort_Int32
  MODULE PURE SUBROUTINE HeapSort_Int64(array)
    INTEGER(INT64), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE HeapSort_Int64
  MODULE PURE SUBROUTINE HeapSort_Real32(array)
    REAL(REAL32), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE HeapSort_Real32
  MODULE PURE SUBROUTINE HeapSort_Real64(array)
    REAL(REAL64), INTENT(INOUT) :: array(:)
    !! vector to sort, overwritten in ascending order
  END SUBROUTINE HeapSort_Real64
END INTERFACE HeapSort

!----------------------------------------------------------------------------
!                                                           ArgHeapSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Indirect sort of a vector by heap sort.
!
! Computes the indices that sort `array` in ascending order by heap
! sort. `array` is not changed.
!
! The routine sets `arg = [1, 2, ..., n]` first, then reorders it. It
! ignores the values of `arg` on entry. On exit, `array(arg)` is in
! ascending order.
!
! Here `n` is `SIZE(array)`. If `arg` is longer, the routine sets its
! other entries to 0. If `arg` is shorter, the routine sorts only the
! first `SIZE(arg)` entries of `array`.
!
! The sort is not stable. It is available for `INT8`, `INT16`, `INT32`,
! `INT64`, `REAL32` and `REAL64`.
!
! @note
! `arg` is declared with lower bound 0, but its values are the usual
! 1-based indices of `array`.
! @endnote
!
! @warning
! NaN is not supported. A real vector that contains a NaN is not sorted
! correctly.
! @endwarning
!
! Changes:
!   - 2026-12-12: `arg` can be longer than `array`
!
! Formula:
!   $$ array(arg_i) \le array(arg_{i+1}), \quad i = 1, \dots, n-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/ArgHeapSort_test_1.F90)
! - [test 2](|base|Utility/examples/ArgHeapSort_test_2.F90)
! - [test 3](|base|Utility/examples/ArgHeapSort_test_3.F90)
!   `arg` and `array` of different sizes
!
! See also: [[HeapSort]], [[ArgIntroSort]]

INTERFACE ArgHeapSort
  MODULE PURE SUBROUTINE ArgHeapSort_Int8(array, arg)
    INTEGER(INT8), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(0:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgHeapSort_Int8

  MODULE PURE SUBROUTINE ArgHeapSort_Int16(array, arg)
    INTEGER(INT16), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(0:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgHeapSort_Int16

  MODULE PURE SUBROUTINE ArgHeapSort_Int32(array, arg)
    INTEGER(INT32), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(0:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgHeapSort_Int32

  MODULE PURE SUBROUTINE ArgHeapSort_Int64(array, arg)
    INTEGER(INT64), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(0:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgHeapSort_Int64

  MODULE PURE SUBROUTINE ArgHeapSort_Real32(array, arg)
    REAL(REAL32), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(0:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgHeapSort_Real32

  MODULE PURE SUBROUTINE ArgHeapSort_Real64(array, arg)
    REAL(REAL64), INTENT(IN) :: array(:)
    !! vector to sort, not changed
    INTEGER(I4B), INTENT(OUT) :: arg(0:)
    !! sort indices, normally `SIZE(arg) = SIZE(array)`
  END SUBROUTINE ArgHeapSort_Real64
END INTERFACE ArgHeapSort

!----------------------------------------------------------------------------
!                                                             QuickSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Sorts a part of a vector in place.
!
! Sorts `vect1(low:high)` in ascending order. Entries outside
! `low:high` stay unchanged.
!
! If `low >= high`, nothing changes. To pass an empty vector, use
! `low = 1` and `high = 0`.
!
! The cost is $O(n \log n)$ for every input. This includes sorted,
! reverse sorted and constant vectors. The sort is not stable.
!
! It is available for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32` and
! `REAL64`.
!
! @warning
! `low` and `high` are not checked. Keep `1 <= low` and
! `high <= SIZE(vect1)`. Otherwise the access is out of bounds.
!
! NaN is not supported. A real `vect1` that contains a NaN is not sorted
! correctly.
! @endwarning
!
! Formula:
!   $$ vect1_i \le vect1_{i+1}, \quad i = low, \dots, high-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/QuickSort_test_1.F90)
! - [test 2](|base|Utility/examples/QuickSort_test_2.F90)
! - [test 13](|base|Utility/examples/QuickSort_test_13.F90)
!   sorted, reverse sorted and constant input
! - [test 17](|base|Utility/examples/QuickSort_test_17.F90)
!   sub-ranges and empty ranges
!
! See also: [[IntroSort]]

INTERFACE QuickSort
  MODULE RECURSIVE PURE SUBROUTINE QuickSort1vectInt8(vect1, low, high)
    INTEGER(INT8), INTENT(INOUT) :: vect1(:)
    !! vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort1vectInt8
  MODULE RECURSIVE PURE SUBROUTINE QuickSort1vectInt16(vect1, low, high)
    INTEGER(INT16), INTENT(INOUT) :: vect1(:)
    !! vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort1vectInt16
  MODULE RECURSIVE PURE SUBROUTINE QuickSort1vectInt32(vect1, low, high)
    INTEGER(INT32), INTENT(INOUT) :: vect1(:)
    !! vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort1vectInt32
  MODULE RECURSIVE PURE SUBROUTINE QuickSort1vectInt64(vect1, low, high)
    INTEGER(INT64), INTENT(INOUT) :: vect1(:)
    !! vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort1vectInt64
  MODULE RECURSIVE PURE SUBROUTINE QuickSort1vectReal32(vect1, low, high)
    REAL(REAL32), INTENT(INOUT) :: vect1(:)
    !! vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort1vectReal32
  MODULE RECURSIVE PURE SUBROUTINE QuickSort1vectReal64(vect1, low, high)
    REAL(REAL64), INTENT(INOUT) :: vect1(:)
    !! vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort1vectReal64
END INTERFACE QuickSort

!----------------------------------------------------------------------------
!                                                             QuickSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Sorts two vectors by the entries of the first one.
!
! Sorts `vect1(low:high)` in ascending order. It applies the same
! permutation to `vect2(low:high)`, so the pairs `(vect1(i), vect2(i))`
! stay together.
!
! The sort compares only `vect1`. Ties in `vect1` are not broken by
! `vect2`. The order of tied entries is not defined.
!
! Each vector is `INTEGER(I4B)` or `REAL(DFP)`. This gives four
! combinations.
!
! If `low >= high`, nothing changes. The cost is $O(n \log n)$ for every
! input. It uses a temporary index vector of size `high - low + 1`.
!
! @warning
! `low` and `high` are not checked. Keep `1 <= low`, and keep `high`
! within the size of both vectors. Otherwise the access is out of
! bounds.
!
! NaN is not supported in `vect1`. A real `vect1` that contains a NaN is
! not sorted correctly.
! @endwarning
!
! Formula:
!   $$ vect1_i \le vect1_{i+1}, \quad i = low, \dots, high-1 $$
!
! Examples
!
! - [test 3](|base|Utility/examples/QuickSort_test_3.F90)
!   integer key, integer vector
! - [test 4](|base|Utility/examples/QuickSort_test_4.F90)
!   integer key, real vector
! - [test 5](|base|Utility/examples/QuickSort_test_5.F90)
!   real key, integer vector
! - [test 6](|base|Utility/examples/QuickSort_test_6.F90)
!   real key, real vector
! - [test 13](|base|Utility/examples/QuickSort_test_13.F90)
! - [test 17](|base|Utility/examples/QuickSort_test_17.F90)
!   sub-ranges, empty ranges and ties
!
! See also: [[ArgIntroSort]]

INTERFACE QuickSort
  MODULE RECURSIVE PURE SUBROUTINE QuickSort2vectIR(vect1, vect2, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector, `vect1(low:high)` is overwritten in ascending order
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort2vectIR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort2vectII(vect1, vect2, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort2vectII

  MODULE PURE RECURSIVE SUBROUTINE QuickSort2vectRI(vect1, vect2, low, high)
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector, `vect1(low:high)` is overwritten in ascending order
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort2vectRI

  MODULE PURE RECURSIVE SUBROUTINE QuickSort2vectRR(vect1, vect2, low, high)
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector, `vect1(low:high)` is overwritten in ascending order
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort2vectRR
END INTERFACE QuickSort

!----------------------------------------------------------------------------
!                                                             QuickSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Sorts three vectors by the entries of the first one.
!
! Sorts `vect1(low:high)` in ascending order. It applies the same
! permutation to `vect2(low:high)` and `vect3(low:high)`, so the rows
! `(vect1(i), vect2(i), vect3(i))` stay together.
!
! The sort compares only `vect1`. Ties in `vect1` are not broken by
! the other vectors. The order of tied entries is not defined.
!
! Each vector is `INTEGER(I4B)` or `REAL(DFP)`. This gives eight
! combinations.
!
! If `low >= high`, nothing changes. The cost is $O(n \log n)$ for every
! input. It uses a temporary index vector of size `high - low + 1`.
!
! @warning
! `low` and `high` are not checked. Keep `1 <= low`, and keep `high`
! within the size of every vector. Otherwise the access is out of
! bounds.
!
! NaN is not supported in `vect1`. A real `vect1` that contains a NaN is
! not sorted correctly.
! @endwarning
!
! Formula:
!   $$ vect1_i \le vect1_{i+1}, \quad i = low, \dots, high-1 $$
!
! Examples
!
! - [test 7](|base|Utility/examples/QuickSort_test_7.F90)
!   integer, integer, integer
! - [test 8](|base|Utility/examples/QuickSort_test_8.F90)
!   integer, integer, real
! - [test 9](|base|Utility/examples/QuickSort_test_9.F90)
!   real, real, real
! - [test 14](|base|Utility/examples/QuickSort_test_14.F90)
! - [test 17](|base|Utility/examples/QuickSort_test_17.F90)
!   sub-ranges and empty ranges
!
! See also: [[ArgIntroSort]]

INTERFACE QuickSort
  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectIII(vect1, vect2, vect3, &
                                                     low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect3
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectIII

  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectIIR(vect1, vect2, vect3, &
                                                     low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect2
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect3
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectIIR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectIRR(vect1, vect2, vect3, &
                                                     low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2, vect3
    !! vectors that follow `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectIRR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectIRI(vect1, vect2, vect3, &
                                                     low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect3
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectIRI

  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectRRR(vect1, vect2, vect3, &
                                                     low, high)
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect3
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectRRR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectRRI(vect1, vect2, vect3, &
                                                     low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect3
    !! vector that follows `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect2
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectRRI

  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectRIR(vect1, vect2, vect3, &
                                                     low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect3
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectRIR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort3vectRII(vect1, vect2, vect3, &
                                                     low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2, vect3
    !! vectors that follow `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort3vectRII
END INTERFACE QuickSort

!----------------------------------------------------------------------------
!                                                             QuickSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Sorts four vectors by the entries of the first one.
!
! Sorts `vect1(low:high)` in ascending order. It applies the same
! permutation to `vect2`, `vect3` and `vect4`, entries `low:high`. The
! rows `(vect1(i), vect2(i), vect3(i), vect4(i))` stay together.
!
! The sort compares only `vect1`. Ties in `vect1` are not broken by
! the other vectors. The order of tied entries is not defined.
!
! Each vector is `INTEGER(I4B)` or `REAL(DFP)`. This gives all sixteen
! combinations.
!
! If `low >= high`, nothing changes. The cost is $O(n \log n)$ for every
! input. It uses a temporary index vector of size `high - low + 1`.
!
! @warning
! `low` and `high` are not checked. Keep `1 <= low`, and keep `high`
! within the size of every vector. Otherwise the access is out of
! bounds.
!
! NaN is not supported in `vect1`. A real `vect1` that contains a NaN is
! not sorted correctly.
! @endwarning
!
! Formula:
!   $$ vect1_i \le vect1_{i+1}, \quad i = low, \dots, high-1 $$
!
! Examples
!
! - [test 10](|base|Utility/examples/QuickSort_test_10.F90)
!   integer, integer, integer, integer
! - [test 11](|base|Utility/examples/QuickSort_test_11.F90)
!   real, real, real, real
! - [test 12](|base|Utility/examples/QuickSort_test_12.F90)
!   integer, real, integer, real
! - [test 15](|base|Utility/examples/QuickSort_test_15.F90)
! - [test 16](|base|Utility/examples/QuickSort_test_16.F90)
! - [test 17](|base|Utility/examples/QuickSort_test_17.F90)
!   sub-ranges and empty ranges
!
! See also: [[ArgIntroSort]]

INTERFACE QuickSort
  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIIII(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect3, vect4
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIIII

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIIIR(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect3
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect4
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIIIR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIIRI(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect4
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect3
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIIRI

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIIRR(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect2
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect3, vect4
    !! vectors that follow `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIIRR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIRRR(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2, vect3, vect4
    !! vectors that follow `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIRRR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIRRI(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect4
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2, vect3
    !! vectors that follow `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIRRI

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIRIR(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect3
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2, vect4
    !! vectors that follow `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIRIR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectIRII(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect1, vect3, vect4
    !! vectors to sort, `vect1` is the key
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectIRII

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRRRR(vect1, vect2, vect3, &
                                                      vect4, low, high)
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect3, vect4
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRRRR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRRRI(vect1, vect2, &
                                                      vect3, vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect4
    !! vector that follows `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect3
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRRRI

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRRIR(vect1, vect2, &
                                                      vect3, vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect3
    !! vector that follows `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect2, vect4
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRRIR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRRII(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect3, vect4
    !! vectors that follow `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect2
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRRII

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRIRR(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2
    !! vector that follows `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect3, vect4
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRIRR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRIRI(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2, vect4
    !! vectors that follow `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect3
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRIRI

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRIIR(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2, vect3
    !! vectors that follow `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1, vect4
    !! vectors to sort, `vect1` is the key
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRIIR

  MODULE PURE RECURSIVE SUBROUTINE QuickSort4vectRIII(vect1, vect2, vect3, &
                                                      vect4, low, high)
    INTEGER(I4B), DIMENSION(:), INTENT(INOUT) :: vect2, vect3, vect4
    !! vectors that follow `vect1`
    REAL(DFP), DIMENSION(:), INTENT(INOUT) :: vect1
    !! key vector
    INTEGER(I4B), INTENT(IN) :: low, high
    !! first and last index of the part to sort
  END SUBROUTINE QuickSort4vectRIII
END INTERFACE QuickSort

!----------------------------------------------------------------------------
!                                                                 Sort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns a sorted copy of a vector.
!
! Returns the entries of `x` in ascending order. `x` is not changed.
!
! The optional `name` selects the algorithm. The function uses only the
! first four letters of `name` and converts them to upper case. The
! name is therefore not case sensitive.
!
! - `"INTR..."`, for example `"INTROSORT"`: [[IntroSort]]. This is the
!   default.
! - `"QUIC..."`, for example `"QUICKSORT"`: [[QuickSort]]
! - `"HEAP..."`, for example `"HEAPSORT"`: [[HeapSort]]
! - `"INSE..."`, for example `"INSERTION"`: [[InsertionSort]]
!
! Any other name selects the default.
!
! @warning
! NaN is not supported. The result is not sorted if `x` contains a NaN.
! @endwarning
!
! Changes:
!   - 2026-12-12: `name` can have fewer than four characters
!
! Returns:
!   ans : same type and kind as `x`, the sorted entries of `x`
!
! Formula:
!   $$ ans_i \le ans_{i+1}, \quad i = 1, \dots, n-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/Sort_test_1.F90)
! - [test 2](|base|Utility/examples/Sort_test_2.F90)
! - [test 3](|base|Utility/examples/Sort_test_3.F90)
! - [test 4](|base|Utility/examples/Sort_test_4.F90)
!   short names
!
! See also: [[ArgSort]]

INTERFACE Sort
  MODULE PURE FUNCTION Sort_Int8(x, name) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(INT8) :: ans(SIZE(x))
    !! sorted copy of `x`
  END FUNCTION Sort_Int8
  MODULE PURE FUNCTION Sort_Int16(x, name) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(INT16) :: ans(SIZE(x))
    !! sorted copy of `x`
  END FUNCTION Sort_Int16
  MODULE PURE FUNCTION Sort_Int32(x, name) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(INT32) :: ans(SIZE(x))
    !! sorted copy of `x`
  END FUNCTION Sort_Int32
  MODULE PURE FUNCTION Sort_Int64(x, name) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(INT64) :: ans(SIZE(x))
    !! sorted copy of `x`
  END FUNCTION Sort_Int64
  MODULE PURE FUNCTION Sort_Real32(x, name) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    REAL(REAL32) :: ans(SIZE(x))
    !! sorted copy of `x`
  END FUNCTION Sort_Real32
  MODULE PURE FUNCTION Sort_Real64(x, name) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    REAL(REAL64) :: ans(SIZE(x))
    !! sorted copy of `x`
  END FUNCTION Sort_Real64
END INTERFACE Sort

!----------------------------------------------------------------------------
!                                                                    ArgSort
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Returns the indices that sort a vector.
!
! Returns the indices `ans` such that `x(ans)` is in ascending order.
! `x` is not changed.
!
! The optional `name` selects the algorithm. The function uses only the
! first four letters of `name` and converts them to upper case. The
! name is therefore not case sensitive.
!
! - `"INTR..."`, for example `"INTROSORT"`: [[ArgIntroSort]]. This is
!   the default.
! - `"QUIC..."`, for example `"QUICKSORT"`: also [[ArgIntroSort]]
! - `"HEAP..."`, for example `"HEAPSORT"`: [[ArgHeapSort]]
! - `"INSE..."`, for example `"INSERTION"`: [[ArgInsertionSort]]
!
! Any other name selects the default.
!
! @warning
! NaN is not supported. The result does not sort `x` if `x` contains a
! NaN.
! @endwarning
!
! Changes:
!   - 2026-12-12: `name` can have fewer than four characters
!
! Returns:
!   ans : `INTEGER(I4B)` vector with `SIZE(x)` entries, the indices
!     that sort `x` in ascending order
!
! Formula:
!   $$ x(ans_i) \le x(ans_{i+1}), \quad i = 1, \dots, n-1 $$
!
! Examples
!
! - [test 1](|base|Utility/examples/ArgSort_test_1.F90)
! - [test 2](|base|Utility/examples/ArgSort_test_2.F90)
! - [test 3](|base|Utility/examples/ArgSort_test_3.F90)
! - [test 4](|base|Utility/examples/ArgSort_test_4.F90)
!   short names
!
! See also: [[Sort]]

INTERFACE ArgSort
  MODULE PURE FUNCTION ArgSort_Int8(x, name) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(I4B) :: ans(SIZE(x))
    !! indices that sort `x` in ascending order
  END FUNCTION ArgSort_Int8
  MODULE PURE FUNCTION ArgSort_Int16(x, name) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(I4B) :: ans(SIZE(x))
    !! indices that sort `x` in ascending order
  END FUNCTION ArgSort_Int16
  MODULE PURE FUNCTION ArgSort_Int32(x, name) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(I4B) :: ans(SIZE(x))
    !! indices that sort `x` in ascending order
  END FUNCTION ArgSort_Int32
  MODULE PURE FUNCTION ArgSort_Int64(x, name) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(I4B) :: ans(SIZE(x))
    !! indices that sort `x` in ascending order
  END FUNCTION ArgSort_Int64
  MODULE PURE FUNCTION ArgSort_Real32(x, name) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(I4B) :: ans(SIZE(x))
    !! indices that sort `x` in ascending order
  END FUNCTION ArgSort_Real32
  MODULE PURE FUNCTION ArgSort_Real64(x, name) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: x(:)
    !! vector to sort, not changed
    CHARACTER(*), OPTIONAL, INTENT(IN) :: name
    !! algorithm name, default `"INTROSORT"`
    INTEGER(I4B) :: ans(SIZE(x))
    !! indices that sort `x` in ascending order
  END FUNCTION ArgSort_Real64
END INTERFACE ArgSort

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SortUtility
