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
! summary: Partition methods used by the sort routines
!
! This module has the partition step of the introsort routines.
! It holds two generic routines.
!
! - [[partition]] reorders the values `this(left:right)` in place.
! - [[argPartition]] reorders the index vector `idx(left:right)`.
!   It leaves the values `this` unchanged.
!
! In both routines the first entry of the range is the pivot.
! The routines do not choose the pivot. The caller moves it to `left`.
!
! Both work for `INT8`, `INT16`, `INT32`, `INT64`, `REAL32` and
! `REAL64` values.
!
! The code follows the partition routine of the coretran library.
! See
! https://github.com/leonfoks/coretran/blob/master/src/core/m_partition.f90

MODULE PartitionUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE
PUBLIC :: partition
PUBLIC :: argPartition

!----------------------------------------------------------------------------
!                                                                 Partition
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Partitions a vector in place around a pivot value
!
! Partitions `this(left:right)` in place around a pivot value.
!
! The pivot value is `this(left)` on entry. This routine does not
! choose it. The caller must move the wanted pivot to `this(left)`.
!
! On return:
!
! - `this(iPivot)` holds the pivot value.
! - `this(left:iPivot-1)` are less than or equal to the pivot value.
! - `this(iPivot+1:right)` are greater than or equal to the pivot value.
! - Entries of `this` outside `left:right` are not changed.
!
! Entries equal to the pivot value can go to both parts. If many entries
! are equal, the two parts have nearly the same size.
!
! The input value of `iPivot` is not used.
!
! Changes:
!   - 2026-12-12: entries equal to the pivot value go to both parts, they
!     all went to the left part
!
! @note
! The routine does not check the range.
! The caller must ensure `1 <= left <= right <= SIZE(this)`.
! @endnote
!
! This generic works for `INT8`, `INT16`, `INT32` and `INT64` integers
! and for `REAL32` and `REAL64` reals.
!
! Formula:
!   Here `p` is the pivot value.
!   $$ this_k \le p, \quad left \le k < iPivot $$
!   $$ this_{iPivot} = p $$
!   $$ this_k \ge p, \quad iPivot < k \le right $$
!
! Examples
!
! - [test 1](|base|PartitionUtility/examples/Partition_test_1.F90)
! - [test 2](|base|PartitionUtility/examples/Partition_test_2.F90)
! - [test 3](|base|PartitionUtility/examples/Partition_test_3.F90)
! - [test 4](|base|PartitionUtility/examples/Partition_test_4.F90)
!   with many equal entries
!
! See also: [[argPartition]]

INTERFACE partition
  MODULE PURE SUBROUTINE partition_Real32(this, left, right, iPivot)
    REAL(REAL32), INTENT(INOUT) :: this(:)
    !! vector to partition, only `this(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first index of the range, holds the pivot value
    INTEGER(I4B), INTENT(IN) :: right
    !! last index of the range
    INTEGER(I4B), INTENT(OUT) :: iPivot
    !! final index of the pivot value
  END SUBROUTINE partition_Real32

  MODULE PURE SUBROUTINE partition_Real64(this, left, right, iPivot)
    REAL(REAL64), INTENT(INOUT) :: this(:)
    !! vector to partition, only `this(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first index of the range, holds the pivot value
    INTEGER(I4B), INTENT(IN) :: right
    !! last index of the range
    INTEGER(I4B), INTENT(OUT) :: iPivot
    !! final index of the pivot value
  END SUBROUTINE partition_Real64

  MODULE PURE SUBROUTINE partition_Int8(this, left, right, iPivot)
    INTEGER(INT8), INTENT(INOUT) :: this(:)
    !! vector to partition, only `this(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first index of the range, holds the pivot value
    INTEGER(I4B), INTENT(IN) :: right
    !! last index of the range
    INTEGER(I4B), INTENT(OUT) :: iPivot
    !! final index of the pivot value
  END SUBROUTINE partition_Int8

  MODULE PURE SUBROUTINE partition_Int16(this, left, right, iPivot)
    INTEGER(INT16), INTENT(INOUT) :: this(:)
    !! vector to partition, only `this(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first index of the range, holds the pivot value
    INTEGER(I4B), INTENT(IN) :: right
    !! last index of the range
    INTEGER(I4B), INTENT(OUT) :: iPivot
    !! final index of the pivot value
  END SUBROUTINE partition_Int16

  MODULE PURE SUBROUTINE partition_Int32(this, left, right, iPivot)
    INTEGER(INT32), INTENT(INOUT) :: this(:)
    !! vector to partition, only `this(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first index of the range, holds the pivot value
    INTEGER(I4B), INTENT(IN) :: right
    !! last index of the range
    INTEGER(I4B), INTENT(OUT) :: iPivot
    !! final index of the pivot value
  END SUBROUTINE partition_Int32

  MODULE PURE SUBROUTINE partition_int64(this, left, right, iPivot)
    INTEGER(INT64), INTENT(INOUT) :: this(:)
    !! vector to partition, only `this(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first index of the range, holds the pivot value
    INTEGER(I4B), INTENT(IN) :: right
    !! last index of the range
    INTEGER(I4B), INTENT(OUT) :: iPivot
    !! final index of the pivot value
  END SUBROUTINE partition_int64

END INTERFACE

!----------------------------------------------------------------------------
!                                                             argPartition
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Partitions an index vector around a pivot value
!
! Partitions the index vector `idx(left:right)` around a pivot value.
! The values in `this` are not changed. Only `idx` is reordered.
!
! The pivot value is `this(idx(left))`. This routine does not choose
! it. The caller must place the wanted pivot index at `idx(left)`.
!
! On return:
!
! - `idx(i)` holds the index of the pivot value.
! - `this(idx(left:i-1))` are less than or equal to the pivot value.
! - `this(idx(i+1:right))` are greater than or equal to the pivot value.
! - `idx(left:right)` is a permutation of its input.
! - Entries of `idx` outside `left:right` are not changed.
!
! Entries equal to the pivot value can go to both parts. If many entries
! are equal, the two parts have nearly the same size.
!
! The input value of `i` is not used.
!
! Changes:
!   - 2026-12-12: entries equal to the pivot value go to both parts, they
!     all went to the left part
!
! @note
! The routine does not check the range.
! The caller must ensure `1 <= left <= right <= SIZE(idx)`
! and that every entry of `idx(left:right)` is a valid index of `this`.
! @endnote
!
! This generic works for `INT8`, `INT16`, `INT32` and `INT64` integers
! and for `REAL32` and `REAL64` reals.
!
! Formula:
!   Here `p` is the pivot value.
!   $$ this_{idx_k} \le p, \quad left \le k < i $$
!   $$ this_{idx_i} = p $$
!   $$ this_{idx_k} \ge p, \quad i < k \le right $$
!
! Examples
!
! - [test 1](|base|PartitionUtility/examples/ArgPartition_test_1.F90)
! - [test 2](|base|PartitionUtility/examples/ArgPartition_test_2.F90)
! - [test 3](|base|PartitionUtility/examples/ArgPartition_test_3.F90)
! - [test 4](|base|PartitionUtility/examples/ArgPartition_test_4.F90)
!   with many equal entries
!
! See also: [[partition]]

INTERFACE argPartition
  MODULE PURE SUBROUTINE argPartition_Real32(this, idx, left, right, i)
    REAL(REAL32), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: idx(:)
    !! indices into `this`, only `idx(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first position of the range in `idx`, holds the pivot index
    INTEGER(I4B), INTENT(IN) :: right
    !! last position of the range in `idx`
    INTEGER(I4B), INTENT(OUT) :: i
    !! final position of the pivot index in `idx`
  END SUBROUTINE argPartition_Real32

  MODULE PURE SUBROUTINE argPartition_Real64(this, idx, left, right, i)
    REAL(REAL64), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: idx(:)
    !! indices into `this`, only `idx(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first position of the range in `idx`, holds the pivot index
    INTEGER(I4B), INTENT(IN) :: right
    !! last position of the range in `idx`
    INTEGER(I4B), INTENT(OUT) :: i
    !! final position of the pivot index in `idx`
  END SUBROUTINE argPartition_Real64

  MODULE PURE SUBROUTINE argPartition_Int8(this, idx, left, right, i)
    INTEGER(INT8), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: idx(:)
    !! indices into `this`, only `idx(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first position of the range in `idx`, holds the pivot index
    INTEGER(I4B), INTENT(IN) :: right
    !! last position of the range in `idx`
    INTEGER(I4B), INTENT(OUT) :: i
    !! final position of the pivot index in `idx`
  END SUBROUTINE argPartition_Int8

  MODULE PURE SUBROUTINE argPartition_Int16(this, idx, left, right, i)
    INTEGER(INT16), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: idx(:)
    !! indices into `this`, only `idx(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first position of the range in `idx`, holds the pivot index
    INTEGER(I4B), INTENT(IN) :: right
    !! last position of the range in `idx`
    INTEGER(I4B), INTENT(OUT) :: i
    !! final position of the pivot index in `idx`
  END SUBROUTINE argPartition_Int16

  MODULE PURE SUBROUTINE argPartition_Int32(this, idx, left, right, i)
    INTEGER(INT32), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: idx(:)
    !! indices into `this`, only `idx(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first position of the range in `idx`, holds the pivot index
    INTEGER(I4B), INTENT(IN) :: right
    !! last position of the range in `idx`
    INTEGER(I4B), INTENT(OUT) :: i
    !! final position of the pivot index in `idx`
  END SUBROUTINE argPartition_Int32

  MODULE PURE SUBROUTINE argPartition_Int64(this, idx, left, right, i)
    INTEGER(INT64), INTENT(IN) :: this(:)
    !! values, not changed
    INTEGER(I4B), INTENT(INOUT) :: idx(:)
    !! indices into `this`, only `idx(left:right)` is reordered
    INTEGER(I4B), INTENT(IN) :: left
    !! first position of the range in `idx`, holds the pivot index
    INTEGER(I4B), INTENT(IN) :: right
    !! last position of the range in `idx`
    INTEGER(I4B), INTENT(OUT) :: i
    !! final position of the pivot index in `idx`
  END SUBROUTINE argPartition_Int64

END INTERFACE argPartition

END MODULE PartitionUtility
