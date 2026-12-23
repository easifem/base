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
! summary: Allocates or reallocates vectors and arrays.
!
! The module provides the generic subroutine `Reallocate`. It makes an
! allocatable array ready to hold a requested size or shape. It then
! sets the entries to zero, or to `.FALSE.` for a logical array.
!
! `Reallocate` never keeps the old values. It is not a resize that
! copies data.
!
! `Reallocate` works for these arrays:
!
! - logical arrays of rank 1 to 3,
! - real arrays of rank 1 to 7, kind `REAL32` or `REAL64`,
! - complex arrays of rank 1 to 3, kind `REAL32` or `REAL64`,
! - integer arrays of rank 1 and 2, kind `INT8` to `INT64`,
! - integer arrays of rank 3 to 7, kind `INT32` or `INT64`,
! - up to six integer or real vectors in one call,
! - a real vector with one or two integer vectors, as used for sparse
!   storage.
!
! You give the shape as separate sizes or as one vector `s`.
! Every form accepts the optional `isExpand` and `expandFactor`.
! For each array, `Reallocate` follows these rules:
!
! 1. If the array is not allocated, it allocates the exact size or
!    shape.
! 2. If `isExpand` is false or absent, it reallocates the array only
!    when the size or shape differs.
! 3. If `isExpand` is true, it keeps every extent that is large
!    enough. It grows an extent that is too small to
!    `n * expandFactor`, where `n` is the requested extent.
!    `expandFactor` should be at least 1. The new extent is `n` if the
!    factor is smaller, or if the product overflows.
! 4. If a lower bound of the array is not 1, it reallocates the array.
!    Every lower bound is 1 on return.
!
! A newly allocated array is zero everywhere. If `isExpand` keeps a
! larger array, it zeroes only the requested leading part. The other
! entries keep their values.
!
! Changes:
!   - 2026-11-13: logical arrays of rank 2 and 3, and the `s` form for
!     logical vectors
!   - 2026-12-12: arrays with a lower bound other than 1 are reallocated
!   - 2026-12-12: an `expandFactor` less than 1, or an overflow, no longer
!     gives an array that is too small
!   - 2026-12-23: complex arrays of rank 1 to 3 (#1238)

MODULE ReallocateUtility
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64

IMPLICIT NONE

PRIVATE

PUBLIC :: Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a logical vector.
!
! Makes the logical vector `mat` ready to hold `row` entries. It sets
! `mat(1:row)` to `.FALSE.`. The old values are not kept.
!
! 1. If `mat` is not allocated, it allocates `row` entries.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when `SIZE(mat)` differs from `row`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps `mat`
!    when `SIZE(mat) >= row`. Otherwise it allocates
!    `row * expandFactor` entries and sets all of them to `.FALSE.`.
!
! A kept vector changes only in `mat(1:row)`. The entries after `row`
! keep their values.
!
! You can give the size as a vector `s`. Then the size is `s(1)`, and
! the other entries of `s` are not used.
!
! Changes:
!   - 2026-11-13: added the `s` form (`Reallocate_Logical_R1b`)
!
! Formula:
!   $$n = \begin{cases}
!     \mathrm{row}, & \text{mat is not allocated} \\
!     \mathrm{row}, & \text{isExpand is false} \\
!     n_{old}, & \text{isExpand}, n_{old} \ge \mathrm{row} \\
!     \mathrm{row} \cdot f, & \text{isExpand}, n_{old} < \mathrm{row}
!   \end{cases}$$
!
!   where $n = \mathrm{SIZE(mat)}$ and $f$ is `expandFactor`.
!
! Examples
!
! - [test 1](|base|ReallocateUtility/examples/Reallocate_test_1.F90)
! - [test 23](|base|ReallocateUtility/examples/Reallocate_test_23.F90)
!   size given as a vector
! - [test 29](|base|ReallocateUtility/examples/Reallocate_test_29.F90)
!   edge cases
!
! See also: [[Reallocate_Logical_R2]], [[Reallocate_Logical_R3]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Logical_R1(mat, row, isExpand, &
                                               expandFactor)
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= row on return
    INTEGER(I4B), INTENT(IN) :: row
    !! required size, row >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Logical_R1

  MODULE PURE SUBROUTINE Reallocate_Logical_R1b(mat, s, isExpand, &
                                                expandFactor)
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= s(1) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in s(1), SIZE(s) >= 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Logical_R1b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Allocates or reallocates a logical rank-2 array.
!
! Makes the logical matrix `mat` ready to hold `row` rows and `col`
! columns. It sets the block `mat(1:row, 1:col)` to `.FALSE.`. The old
! values are not kept.
!
! 1. If `mat` is not allocated, it allocates the shape `[row, col]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from `[row, col]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! A newly allocated matrix is `.FALSE.` everywhere. A kept matrix
! changes only in the leading block. The other entries keep their
! values.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:2)`, and the other entries of `s` are not used.
!
! Formula:
!   $$n_k = \begin{cases}
!     r_k, & \text{isExpand is false} \\
!     n_k^{old}, & \text{isExpand}, n_k^{old} \ge r_k \\
!     r_k \cdot f, & \text{isExpand}, n_k^{old} < r_k
!   \end{cases}$$
!
!   where $n_k$ is the k-th extent of mat, $r = (\mathrm{row},
!   \mathrm{col})$ and $f$ is `expandFactor`.
!
! Examples
!
! - [test 24](|base|ReallocateUtility/examples/Reallocate_test_24.F90)
!
! See also: [[Reallocate_Logical_R1]], [[Reallocate_Logical_R3]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Logical_R2(mat, row, col, isExpand, &
                                               expandFactor)
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= [row, col] on return
    INTEGER(I4B), INTENT(IN) :: row
    !! required number of rows, row >= 0
    INTEGER(I4B), INTENT(IN) :: col
    !! required number of columns, col >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Logical_R2

  MODULE PURE SUBROUTINE Reallocate_Logical_R2b(mat, s, isExpand, &
                                                expandFactor)
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= s(1:2) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [row, col], SIZE(s) >= 2
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Logical_R2b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-11-13
! summary: Allocates or reallocates a logical rank-3 array.
!
! Makes the logical array `mat` ready to hold the shape `[i1, i2, i3]`.
! It sets the block `mat(1:i1, 1:i2, 1:i3)` to `.FALSE.`. The old
! values are not kept.
!
! 1. If `mat` is not allocated, it allocates the shape `[i1, i2, i3]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from
!    `[i1, i2, i3]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! A newly allocated array is `.FALSE.` everywhere. A kept array changes
! only in the leading block. The other entries keep their values.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:3)`, and the other entries of `s` are not used.
!
! Formula:
!   $$n_k = \begin{cases}
!     r_k, & \text{isExpand is false} \\
!     n_k^{old}, & \text{isExpand}, n_k^{old} \ge r_k \\
!     r_k \cdot f, & \text{isExpand}, n_k^{old} < r_k
!   \end{cases}$$
!
!   where $n_k$ is the k-th extent of mat, $r = (i_1, i_2, i_3)$ and
!   $f$ is `expandFactor`.
!
! Examples
!
! - [test 25](|base|ReallocateUtility/examples/Reallocate_test_25.F90)
!
! See also: [[Reallocate_Logical_R1]], [[Reallocate_Logical_R2]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Logical_R3(mat, i1, i2, i3, isExpand, &
                                               expandFactor)
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, i2, i3] on return
    INTEGER(I4B), INTENT(IN) :: i1
    !! required first extent, i1 >= 0
    INTEGER(I4B), INTENT(IN) :: i2
    !! required second extent, i2 >= 0
    INTEGER(I4B), INTENT(IN) :: i3
    !! required third extent, i3 >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Logical_R3

  MODULE PURE SUBROUTINE Reallocate_Logical_R3b(mat, s, isExpand, &
                                                expandFactor)
    LOGICAL(LGT), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:3) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, i2, i3], SIZE(s) >= 3
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Logical_R3b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real vector.
!
! Makes the real vector `mat` ready to hold `row` entries. It sets
! `mat(1:row)` to zero. The old values are not kept.
!
! 1. If `mat` is not allocated, it allocates `row` entries.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when `SIZE(mat)` differs from `row`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps `mat`
!    when `SIZE(mat) >= row`. Otherwise it allocates
!    `row * expandFactor` entries and sets all of them to zero.
!
! A kept vector changes only in `mat(1:row)`. The entries after `row`
! keep their values.
!
! You can give the size as a vector `s`. Then the size is `s(1)`, and
! the other entries of `s` are not used.
!
! Both `REAL64` and `REAL32` vectors are supported.
!
! Formula:
!   $$n = \begin{cases}
!     \mathrm{row}, & \text{mat is not allocated} \\
!     \mathrm{row}, & \text{isExpand is false} \\
!     n_{old}, & \text{isExpand}, n_{old} \ge \mathrm{row} \\
!     \mathrm{row} \cdot f, & \text{isExpand}, n_{old} < \mathrm{row}
!   \end{cases}$$
!
!   where $n = \mathrm{SIZE(mat)}$ and $f$ is `expandFactor`.
!
! Examples
!
! - [test 2](|base|ReallocateUtility/examples/Reallocate_test_2.F90)
! - [test 22](|base|ReallocateUtility/examples/Reallocate_test_22.F90)
!   new larger array is zero everywhere
! - [test 29](|base|ReallocateUtility/examples/Reallocate_test_29.F90)
!   edge cases

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R1(mat, row, isExpand, &
                                              expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= row on return
    INTEGER(I4B), INTENT(IN) :: row
    !! required size, row >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R1

  MODULE PURE SUBROUTINE Reallocate_Real64_R1b(mat, s, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= s(1) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in s(1), SIZE(s) >= 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R1b

  MODULE PURE SUBROUTINE Reallocate_Real32_R1(mat, row, isExpand, &
                                              expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= row on return
    INTEGER(I4B), INTENT(IN) :: row
    !! required size, row >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R1

  MODULE PURE SUBROUTINE Reallocate_Real32_R1b(mat, s, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= s(1) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in s(1), SIZE(s) >= 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R1b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real rank-2 array.
!
! Makes the real matrix `mat` ready to hold `row` rows and `col`
! columns. It sets the block `mat(1:row, 1:col)` to zero. The old
! values are not kept.
!
! 1. If `mat` is not allocated, it allocates the shape `[row, col]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from `[row, col]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! A newly allocated matrix is zero everywhere. A kept matrix changes
! only in the leading block. The other entries keep their values.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:2)`, and the other entries of `s` are not used.
!
! Both `REAL64` and `REAL32` matrices are supported.
!
! Formula:
!   $$n_k = \begin{cases}
!     r_k, & \text{mat is not allocated or isExpand is false} \\
!     n_k^{old}, & \text{isExpand}, n_k^{old} \ge r_k \\
!     r_k \cdot f, & \text{isExpand}, n_k^{old} < r_k
!   \end{cases}$$
!
!   where $n_k$ is the k-th extent of mat, $r = (\mathrm{row},
!   \mathrm{col})$ and $f$ is `expandFactor`.
!
! Examples
!
! - [test 4](|base|ReallocateUtility/examples/Reallocate_test_4.F90)
! - [test 29](|base|ReallocateUtility/examples/Reallocate_test_29.F90)
!   edge cases

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R2(mat, row, col, isExpand, &
                                              expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= [row, col] on return
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows row and columns col, both >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R2

  MODULE PURE SUBROUTINE Reallocate_Real64_R2b(mat, s, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= s(1:2) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [row, col], SIZE(s) >= 2
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R2b

  MODULE PURE SUBROUTINE Reallocate_Real32_R2(mat, row, col, isExpand, &
                                              expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= [row, col] on return
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows row and columns col, both >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R2

  MODULE PURE SUBROUTINE Reallocate_Real32_R2b(mat, s, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= s(1:2) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [row, col], SIZE(s) >= 2
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R2b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real rank-3 array.
!
! Makes the real array `mat` ready to hold the shape `[i1, i2, i3]`.
! It sets the block `mat(1:i1, 1:i2, 1:i3)` to zero. The old values
! are not kept.
!
! 1. If `mat` is not allocated, it allocates the shape `[i1, i2, i3]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from
!    `[i1, i2, i3]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! A newly allocated array is zero everywhere. A kept array changes only
! in the leading block. The other entries keep their values.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:3)`, and the other entries of `s` are not used.
!
! Both `REAL64` and `REAL32` arrays are supported.
!
! Formula:
!   $$n_k = \begin{cases}
!     r_k, & \text{mat is not allocated or isExpand is false} \\
!     n_k^{old}, & \text{isExpand}, n_k^{old} \ge r_k \\
!     r_k \cdot f, & \text{isExpand}, n_k^{old} < r_k
!   \end{cases}$$
!
!   where $n_k$ is the k-th extent of mat, $r = (i_1, i_2, i_3)$ and
!   $f$ is `expandFactor`.
!
! Examples
!
! - [test 6](|base|ReallocateUtility/examples/Reallocate_test_6.F90)
! - [test 26](|base|ReallocateUtility/examples/Reallocate_test_26.F90)
!   with `isExpand`
! - [test 29](|base|ReallocateUtility/examples/Reallocate_test_29.F90)
!   edge cases

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R3(mat, i1, i2, i3, isExpand, &
                                              expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, i2, i3] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R3

  MODULE PURE SUBROUTINE Reallocate_Real64_R3b(mat, s, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:3) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, i2, i3], SIZE(s) >= 3
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R3b

  MODULE PURE SUBROUTINE Reallocate_Real32_R3(mat, i1, i2, i3, isExpand, &
                                              expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, i2, i3] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R3

  MODULE PURE SUBROUTINE Reallocate_Real32_R3b(mat, s, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:3) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, i2, i3], SIZE(s) >= 3
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R3b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Allocates or reallocates a complex vector.
!
! Makes the complex vector `mat` ready to hold `row` entries. It sets
! `mat(1:row)` to zero. The old values are not kept.
!
! The rules are those of [[Reallocate_Real64_R1]]:
!
! 1. If `mat` is not allocated, it allocates `row` entries.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when `SIZE(mat)` differs from `row`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps `mat`
!    when `SIZE(mat) >= row`. Otherwise it allocates
!    `row * expandFactor` entries and sets all of them to zero.
!
! You can give the size as a vector `s`. Then the size is `s(1)`, and
! the other entries of `s` are not used.
!
! The routine accepts `COMPLEX(REAL64)` and `COMPLEX(REAL32)` arrays.
!
! Examples
!
! - [test 32](|base|ReallocateUtility/examples/Reallocate_test_32.F90)
!
! See also: [[Reallocate_Real64_R1]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Complex64_R1(mat, row, isExpand, &
                                                 expandFactor)
    COMPLEX(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= row on return
    INTEGER(I4B), INTENT(IN) :: row
    !! required size, row >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex64_R1

  MODULE PURE SUBROUTINE Reallocate_Complex64_R1b(mat, s, isExpand, &
                                                  expandFactor)
    COMPLEX(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= s(1) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in s(1), SIZE(s) >= 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex64_R1b

  MODULE PURE SUBROUTINE Reallocate_Complex32_R1(mat, row, isExpand, &
                                                 expandFactor)
    COMPLEX(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= row on return
    INTEGER(I4B), INTENT(IN) :: row
    !! required size, row >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex32_R1

  MODULE PURE SUBROUTINE Reallocate_Complex32_R1b(mat, s, isExpand, &
                                                  expandFactor)
    COMPLEX(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to reallocate, SIZE(mat) >= s(1) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in s(1), SIZE(s) >= 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep a larger vector, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex32_R1b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Allocates or reallocates a complex rank-2 array.
!
! Makes the complex matrix `mat` ready to hold `row` rows and `col`
! columns. It sets the block `mat(1:row, 1:col)` to zero. The old
! values are not kept.
!
! The rules are those of [[Reallocate_Real64_R2]]:
!
! 1. If `mat` is not allocated, it allocates the shape `[row, col]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from `[row, col]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:2)`, and the other entries of `s` are not used.
!
! The routine accepts `COMPLEX(REAL64)` and `COMPLEX(REAL32)` arrays.
!
! Examples
!
! - [test 32](|base|ReallocateUtility/examples/Reallocate_test_32.F90)
!
! See also: [[Reallocate_Real64_R2]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Complex64_R2(mat, row, col, isExpand, &
                                                 expandFactor)
    COMPLEX(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= [row, col] on return
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows row and columns col, both >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex64_R2

  MODULE PURE SUBROUTINE Reallocate_Complex64_R2b(mat, s, isExpand, &
                                                  expandFactor)
    COMPLEX(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= s(1:2) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [row, col], SIZE(s) >= 2
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex64_R2b

  MODULE PURE SUBROUTINE Reallocate_Complex32_R2(mat, row, col, isExpand, &
                                                 expandFactor)
    COMPLEX(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= [row, col] on return
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows row and columns col, both >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex32_R2

  MODULE PURE SUBROUTINE Reallocate_Complex32_R2b(mat, s, isExpand, &
                                                  expandFactor)
    COMPLEX(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! array to reallocate, SHAPE(mat) >= s(1:2) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [row, col], SIZE(s) >= 2
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex32_R2b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2026-12-23
! summary: Allocates or reallocates a complex rank-3 array.
!
! Makes the complex array `mat` ready to hold the shape
! `[i1, i2, i3]`. It sets the block `mat(1:i1, 1:i2, 1:i3)` to zero.
! The old values are not kept.
!
! The rules are those of [[Reallocate_Real64_R3]]:
!
! 1. If `mat` is not allocated, it allocates the shape `[i1, i2, i3]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from
!    `[i1, i2, i3]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:3)`, and the other entries of `s` are not used.
!
! The routine accepts `COMPLEX(REAL64)` and `COMPLEX(REAL32)` arrays.
!
! Examples
!
! - [test 32](|base|ReallocateUtility/examples/Reallocate_test_32.F90)
!
! See also: [[Reallocate_Real64_R3]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Complex64_R3(mat, i1, i2, i3, isExpand, &
                                                 expandFactor)
    COMPLEX(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, i2, i3] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex64_R3

  MODULE PURE SUBROUTINE Reallocate_Complex64_R3b(mat, s, isExpand, &
                                                  expandFactor)
    COMPLEX(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:3) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, i2, i3], SIZE(s) >= 3
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex64_R3b

  MODULE PURE SUBROUTINE Reallocate_Complex32_R3(mat, i1, i2, i3, isExpand, &
                                                 expandFactor)
    COMPLEX(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, i2, i3] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex32_R3

  MODULE PURE SUBROUTINE Reallocate_Complex32_R3b(mat, s, isExpand, &
                                                  expandFactor)
    COMPLEX(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:3) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, i2, i3], SIZE(s) >= 3
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Complex32_R3b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real rank-4 array.
!
! Makes the real array `mat` ready to hold the shape
! `[i1, i2, i3, i4]`. It sets the block `mat(1:i1, 1:i2, 1:i3, 1:i4)`
! to zero. The old values are not kept.
!
! 1. If `mat` is not allocated, it allocates the shape
!    `[i1, i2, i3, i4]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from
!    `[i1, i2, i3, i4]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! A newly allocated array is zero everywhere. A kept array changes only
! in the leading block. The other entries keep their values.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:4)`, and the other entries of `s` are not used.
!
! Both `REAL64` and `REAL32` arrays are supported.
!
! Formula:
!   $$n_k = \begin{cases}
!     r_k, & \text{mat is not allocated or isExpand is false} \\
!     n_k^{old}, & \text{isExpand}, n_k^{old} \ge r_k \\
!     r_k \cdot f, & \text{isExpand}, n_k^{old} < r_k
!   \end{cases}$$
!
!   where $n_k$ is the k-th extent of mat, $r = (i_1, \dots, i_4)$ and
!   $f$ is `expandFactor`.
!
! Examples
!
! - [test 8](|base|ReallocateUtility/examples/Reallocate_test_8.F90)
! - [test 22](|base|ReallocateUtility/examples/Reallocate_test_22.F90)
!   new larger array is zero everywhere
! - [test 26](|base|ReallocateUtility/examples/Reallocate_test_26.F90)
!   with `isExpand`
! - [test 29](|base|ReallocateUtility/examples/Reallocate_test_29.F90)
!   edge cases

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R4(mat, i1, i2, i3, i4, isExpand, &
                                              expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, i2, i3, i4] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R4

  MODULE PURE SUBROUTINE Reallocate_Real64_R4b(mat, s, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:4) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, i2, i3, i4], SIZE(s) >= 4
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R4b

  MODULE PURE SUBROUTINE Reallocate_Real32_R4(mat, i1, i2, i3, i4, isExpand, &
                                              expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, i2, i3, i4] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R4

  MODULE PURE SUBROUTINE Reallocate_Real32_R4b(mat, s, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:4) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, i2, i3, i4], SIZE(s) >= 4
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R4b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real rank-5 array.
!
! Makes the real array `mat` ready to hold the shape
! `[i1, i2, i3, i4, i5]`. It sets the block
! `mat(1:i1, 1:i2, 1:i3, 1:i4, 1:i5)` to zero. The old values are not
! kept.
!
! 1. If `mat` is not allocated, it allocates the shape
!    `[i1, i2, i3, i4, i5]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from
!    `[i1, i2, i3, i4, i5]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! A newly allocated array is zero everywhere. A kept array changes only
! in the leading block. The other entries keep their values.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:5)`, and the other entries of `s` are not used.
!
! Both `REAL64` and `REAL32` arrays are supported.
!
! Formula:
!   $$n_k = \begin{cases}
!     r_k, & \text{mat is not allocated or isExpand is false} \\
!     n_k^{old}, & \text{isExpand}, n_k^{old} \ge r_k \\
!     r_k \cdot f, & \text{isExpand}, n_k^{old} < r_k
!   \end{cases}$$
!
!   where $n_k$ is the k-th extent of mat, $r = (i_1, \dots, i_5)$ and
!   $f$ is `expandFactor`.
!
! Examples
!
! - [test 10](|base|ReallocateUtility/examples/Reallocate_test_10.F90)
! - [test 26](|base|ReallocateUtility/examples/Reallocate_test_26.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R5(mat, i1, i2, i3, i4, i5, &
                                              isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, ..., i5] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R5

  MODULE PURE SUBROUTINE Reallocate_Real64_R5b(mat, s, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:5) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, ..., i5], SIZE(s) >= 5
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R5b

  MODULE PURE SUBROUTINE Reallocate_Real32_R5(mat, i1, i2, i3, i4, i5, &
                                              isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, ..., i5] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R5

  MODULE PURE SUBROUTINE Reallocate_Real32_R5b(mat, s, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:5) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, ..., i5], SIZE(s) >= 5
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R5b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real rank-6 array.
!
! Makes the real array `mat` ready to hold the shape
! `[i1, i2, i3, i4, i5, i6]`. It sets the block
! `mat(1:i1, 1:i2, 1:i3, 1:i4, 1:i5, 1:i6)` to zero. The old values
! are not kept.
!
! 1. If `mat` is not allocated, it allocates the shape
!    `[i1, i2, i3, i4, i5, i6]`.
! 2. If `mat` is allocated and `isExpand` is false or absent, it
!    reallocates `mat` only when its shape differs from
!    `[i1, i2, i3, i4, i5, i6]`.
! 3. If `mat` is allocated and `isExpand` is `.TRUE.`, it keeps each
!    extent that is large enough. It grows an extent that is too small
!    to `n * expandFactor`, where `n` is the requested extent.
!
! A newly allocated array is zero everywhere. A kept array changes only
! in the leading block. The other entries keep their values.
!
! You can give the shape as a vector `s`. Then the shape is
! `s(1:6)`, and the other entries of `s` are not used.
!
! Both `REAL64` and `REAL32` arrays are supported.
!
! Formula:
!   $$n_k = \begin{cases}
!     r_k, & \text{mat is not allocated or isExpand is false} \\
!     n_k^{old}, & \text{isExpand}, n_k^{old} \ge r_k \\
!     r_k \cdot f, & \text{isExpand}, n_k^{old} < r_k
!   \end{cases}$$
!
!   where $n_k$ is the k-th extent of mat, $r = (i_1, \dots, i_6)$ and
!   $f$ is `expandFactor`.
!
! Examples
!
! - [test 12](|base|ReallocateUtility/examples/Reallocate_test_12.F90)
! - [test 26](|base|ReallocateUtility/examples/Reallocate_test_26.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R6(mat, i1, i2, i3, i4, i5, i6, &
                                              isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, ..., i6] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R6

  MODULE PURE SUBROUTINE Reallocate_Real64_R6b(mat, s, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:6) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, ..., i6], SIZE(s) >= 6
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real64_R6b

  MODULE PURE SUBROUTINE Reallocate_Real32_R6(mat, i1, i2, i3, i4, i5, i6, &
                                              isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= [i1, ..., i6] on return
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6
    !! required extents, each >= 0
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R6

  MODULE PURE SUBROUTINE Reallocate_Real32_R6b(mat, s, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to reallocate, SHAPE(mat) >= s(1:6) on return
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape [i1, ..., i6], SIZE(s) >= 6
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true then keep extents that are large enough, default is false
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! growth factor >= 1 used when `isExpand` is true, default is 1
  END SUBROUTINE Reallocate_Real32_R6b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real rank-7 array.
!
! Allocates or reallocates the rank-7 array `mat` to a requested shape.
! The shape is `[i1, i2, i3, i4, i5, i6, i7]`.
! You can also give the shape as the vector `s`.
! Then the routine uses the first 7 entries of `s`.
! Versions exist for `REAL64` and `REAL32` arrays.
!
! 1. If `mat` is not allocated, the routine allocates it with the
!    requested shape. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when its shape differs.
! 3. If `isExpand` is `.TRUE.`, each dimension that is large enough
!    keeps its size. Each dimension that is too small grows to its
!    requested size times `expandFactor`.
! 4. If any dimension grows, the routine reallocates `mat`.
!
! The routine sets the leading block `mat(1:i1, ..., 1:i7)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than the requested shape.
! Then the routine zeroes only the leading block. The other entries
! keep their values.
! @endnote
!
! Examples
!
! - [test 14](|base|ReallocateUtility/examples/Reallocate_test_14.F90)
! - [test 26](|base|ReallocateUtility/examples/Reallocate_test_26.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R7(mat, i1, i2, i3, i4, i5, &
    & i6, i7, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6, i7
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Real64_R7

  MODULE PURE SUBROUTINE Reallocate_Real64_R7b(mat, s, isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 7 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Real64_R7b

  MODULE PURE SUBROUTINE Reallocate_Real32_R7(mat, i1, i2, i3, i4, i5, i6, &
                                              i7, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6, i7
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Real32_R7

  MODULE PURE SUBROUTINE Reallocate_Real32_R7b(mat, s, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 7 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Real32_R7b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates an integer vector.
!
! Allocates or reallocates the vector `mat` to the size `row`.
! You can also give the size as `s(1)` of the vector `s`.
! The routine does not use the other entries of `s`.
! Versions exist for `INT64`, `INT32`, `INT16` and `INT8` vectors.
!
! 1. If `mat` is not allocated, the routine allocates it with `row`
!    entries. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when `SIZE(mat)` is not `row`.
! 3. If `isExpand` is `.TRUE.` and `SIZE(mat)` is less than `row`, the
!    routine reallocates `mat` with `row * expandFactor` entries.
! 4. If `isExpand` is `.TRUE.` and `SIZE(mat)` is at least `row`, the
!    routine keeps `mat`.
!
! The routine sets `mat(1:row)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than `row`.
! Then the routine zeroes only `mat(1:row)`. The other entries keep
! their values.
! @endnote
!
! Examples
!
! - [test 3](|base|ReallocateUtility/examples/Reallocate_test_3.F90)
! - [test 30](|base|ReallocateUtility/examples/Reallocate_test_30.F90)
!   lower bound is not 1 on entry
! - [test 27](|base|ReallocateUtility/examples/Reallocate_test_27.F90)
!   with `isExpand`
! - [test 29](|base|ReallocateUtility/examples/Reallocate_test_29.F90)
!   with size zero

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int64_R1(mat, row, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row
    !! required size
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `row * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int64_R1

  MODULE PURE SUBROUTINE Reallocate_Int64_R1b(mat, s, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in `s(1)`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `s(1) * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int64_R1b

  MODULE PURE SUBROUTINE Reallocate_Int32_R1(mat, row, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row
    !! required size
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `row * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int32_R1

  MODULE PURE SUBROUTINE Reallocate_Int32_R1b(mat, s, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in `s(1)`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `s(1) * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int32_R1b

  MODULE PURE SUBROUTINE Reallocate_Int16_R1(mat, row, isExpand, expandFactor)
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row
    !! required size
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `row * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int16_R1

  MODULE PURE SUBROUTINE Reallocate_Int16_R1b(mat, s, isExpand, expandFactor)
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in `s(1)`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `s(1) * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int16_R1b

  MODULE PURE SUBROUTINE Reallocate_Int8_R1(mat, row, isExpand, expandFactor)
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row
    !! required size
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `row * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int8_R1

  MODULE PURE SUBROUTINE Reallocate_Int8_R1b(mat, s, isExpand, expandFactor)
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: mat(:)
    !! vector to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required size in `s(1)`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps `mat` when it is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! if `mat` is too small, its new size is `s(1) * expandFactor`.
    !! Used only if `isExpand` is `.TRUE.`. Default is 1.
  END SUBROUTINE Reallocate_Int8_R1b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates an integer rank-2 array.
!
! Allocates or reallocates the matrix `mat` to a requested shape.
! The shape is `[row, col]`.
! You can also give the shape as the vector `s`.
! Then the routine uses the first 2 entries of `s`.
! Versions exist for `INT64`, `INT32`, `INT16` and `INT8` matrices.
!
! 1. If `mat` is not allocated, the routine allocates it with the
!    requested shape. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when its shape differs.
! 3. If `isExpand` is `.TRUE.`, each dimension that is large enough
!    keeps its size. Each dimension that is too small grows to its
!    requested size times `expandFactor`.
! 4. If any dimension grows, the routine reallocates `mat`.
!
! The routine sets the leading block `mat(1:row, 1:col)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than the requested shape.
! Then the routine zeroes only the leading block. The other entries
! keep their values.
! @endnote
!
! Examples
!
! - [test 5](|base|ReallocateUtility/examples/Reallocate_test_5.F90)
! - [test 22](|base|ReallocateUtility/examples/Reallocate_test_22.F90)
!   with `isExpand` and `expandFactor`
! - [test 27](|base|ReallocateUtility/examples/Reallocate_test_27.F90)
!   with `isExpand`
! - [test 29](|base|ReallocateUtility/examples/Reallocate_test_29.F90)
!   with size zero

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int64_R2(mat, row, col, isExpand, &
                                             expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows and columns
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R2

  MODULE PURE SUBROUTINE Reallocate_Int64_R2b(mat, s, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 2 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R2b

  MODULE PURE SUBROUTINE Reallocate_Int32_R2(mat, row, col, isExpand, &
                                             expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows and columns
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R2

  MODULE PURE SUBROUTINE Reallocate_Int32_R2b(mat, s, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 2 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R2b

  MODULE PURE SUBROUTINE Reallocate_Int16_R2(mat, row, col, isExpand, &
                                             expandFactor)
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows and columns
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int16_R2

  MODULE PURE SUBROUTINE Reallocate_Int16_R2b(mat, s, isExpand, expandFactor)
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 2 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int16_R2b

  MODULE PURE SUBROUTINE Reallocate_Int8_R2(mat, row, col, isExpand, &
                                            expandFactor)
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: row, col
    !! required number of rows and columns
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int8_R2

  MODULE PURE SUBROUTINE Reallocate_Int8_R2b(mat, s, isExpand, expandFactor)
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! matrix to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 2 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int8_R2b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates an integer rank-3 array.
!
! Allocates or reallocates the rank-3 array `mat` to a requested shape.
! The shape is `[i1, i2, i3]`.
! You can also give the shape as the vector `s`.
! Then the routine uses the first 3 entries of `s`.
! Versions exist for `INT64` and `INT32` arrays.
!
! 1. If `mat` is not allocated, the routine allocates it with the
!    requested shape. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when its shape differs.
! 3. If `isExpand` is `.TRUE.`, each dimension that is large enough
!    keeps its size. Each dimension that is too small grows to its
!    requested size times `expandFactor`.
! 4. If any dimension grows, the routine reallocates `mat`.
!
! The routine sets the leading block `mat(1:i1, 1:i2, 1:i3)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than the requested shape.
! Then the routine zeroes only the leading block. The other entries
! keep their values.
! @endnote
!
! Examples
!
! - [test 7](|base|ReallocateUtility/examples/Reallocate_test_7.F90)
! - [test 27](|base|ReallocateUtility/examples/Reallocate_test_27.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int64_R3(mat, i1, i2, i3, isExpand, &
                                             expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R3

  MODULE PURE SUBROUTINE Reallocate_Int64_R3b(mat, s, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 3 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R3b

  MODULE PURE SUBROUTINE Reallocate_Int32_R3(mat, i1, i2, i3, isExpand, &
                                             expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R3

  MODULE PURE SUBROUTINE Reallocate_Int32_R3b(mat, s, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 3 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R3b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates an integer rank-4 array.
!
! Allocates or reallocates the rank-4 array `mat` to a requested shape.
! The shape is `[i1, i2, i3, i4]`.
! You can also give the shape as the vector `s`.
! Then the routine uses the first 4 entries of `s`.
! Versions exist for `INT64` and `INT32` arrays.
!
! 1. If `mat` is not allocated, the routine allocates it with the
!    requested shape. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when its shape differs.
! 3. If `isExpand` is `.TRUE.`, each dimension that is large enough
!    keeps its size. Each dimension that is too small grows to its
!    requested size times `expandFactor`.
! 4. If any dimension grows, the routine reallocates `mat`.
!
! The routine sets the leading block `mat(1:i1, ..., 1:i4)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than the requested shape.
! Then the routine zeroes only the leading block. The other entries
! keep their values.
! @endnote
!
! Examples
!
! - [test 9](|base|ReallocateUtility/examples/Reallocate_test_9.F90)
! - [test 27](|base|ReallocateUtility/examples/Reallocate_test_27.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int64_R4(mat, i1, i2, i3, i4, isExpand, &
                                             expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R4

  MODULE PURE SUBROUTINE Reallocate_Int64_R4b(mat, s, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 4 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R4b

  MODULE PURE SUBROUTINE Reallocate_Int32_R4(mat, i1, i2, i3, i4, isExpand, &
                                             expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R4

  MODULE PURE SUBROUTINE Reallocate_Int32_R4b(mat, s, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 4 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R4b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates an integer rank-5 array.
!
! Allocates or reallocates the rank-5 array `mat` to a requested shape.
! The shape is `[i1, i2, i3, i4, i5]`.
! You can also give the shape as the vector `s`.
! Then the routine uses the first 5 entries of `s`.
! Versions exist for `INT64` and `INT32` arrays.
!
! 1. If `mat` is not allocated, the routine allocates it with the
!    requested shape. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when its shape differs.
! 3. If `isExpand` is `.TRUE.`, each dimension that is large enough
!    keeps its size. Each dimension that is too small grows to its
!    requested size times `expandFactor`.
! 4. If any dimension grows, the routine reallocates `mat`.
!
! The routine sets the leading block `mat(1:i1, ..., 1:i5)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than the requested shape.
! Then the routine zeroes only the leading block. The other entries
! keep their values.
! @endnote
!
! Examples
!
! - [test 11](|base|ReallocateUtility/examples/Reallocate_test_11.F90)
! - [test 27](|base|ReallocateUtility/examples/Reallocate_test_27.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int64_R5(mat, i1, i2, i3, i4, i5, &
                                             isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R5

  MODULE PURE SUBROUTINE Reallocate_Int64_R5b(mat, s, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 5 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R5b

  MODULE PURE SUBROUTINE Reallocate_Int32_R5(mat, i1, i2, i3, i4, i5, &
                                             isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R5

  MODULE PURE SUBROUTINE Reallocate_Int32_R5b(mat, s, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 5 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R5b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates an integer rank-6 array.
!
! Allocates or reallocates the rank-6 array `mat` to a requested shape.
! The shape is `[i1, i2, i3, i4, i5, i6]`.
! You can also give the shape as the vector `s`.
! Then the routine uses the first 6 entries of `s`.
! Versions exist for `INT64` and `INT32` arrays.
!
! 1. If `mat` is not allocated, the routine allocates it with the
!    requested shape. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when its shape differs.
! 3. If `isExpand` is `.TRUE.`, each dimension that is large enough
!    keeps its size. Each dimension that is too small grows to its
!    requested size times `expandFactor`.
! 4. If any dimension grows, the routine reallocates `mat`.
!
! The routine sets the leading block `mat(1:i1, ..., 1:i6)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than the requested shape.
! Then the routine zeroes only the leading block. The other entries
! keep their values.
! @endnote
!
! Examples
!
! - [test 13](|base|ReallocateUtility/examples/Reallocate_test_13.F90)
! - [test 27](|base|ReallocateUtility/examples/Reallocate_test_27.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int64_R6(mat, i1, i2, i3, i4, i5, i6, &
                                             isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R6

  MODULE PURE SUBROUTINE Reallocate_Int64_R6b(mat, s, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 6 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R6b

  MODULE PURE SUBROUTINE Reallocate_Int32_R6(mat, i1, i2, i3, i4, i5, i6, &
                                             isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R6

  MODULE PURE SUBROUTINE Reallocate_Int32_R6b(mat, s, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 6 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R6b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates an integer rank-7 array.
!
! Allocates or reallocates the rank-7 array `mat` to a requested shape.
! The shape is `[i1, i2, i3, i4, i5, i6, i7]`.
! You can also give the shape as the vector `s`.
! Then the routine uses the first 7 entries of `s`.
! Versions exist for `INT64` and `INT32` arrays.
!
! 1. If `mat` is not allocated, the routine allocates it with the
!    requested shape. It ignores `expandFactor`.
! 2. If `mat` is allocated and `isExpand` is absent or `.FALSE.`, the
!    routine reallocates `mat` when its shape differs.
! 3. If `isExpand` is `.TRUE.`, each dimension that is large enough
!    keeps its size. Each dimension that is too small grows to its
!    requested size times `expandFactor`.
! 4. If any dimension grows, the routine reallocates `mat`.
!
! The routine sets the leading block `mat(1:i1, ..., 1:i7)` to zero.
! A reallocated `mat` is zero everywhere.
!
! @note
! With `isExpand`, a kept `mat` can be larger than the requested shape.
! Then the routine zeroes only the leading block. The other entries
! keep their values.
! @endnote
!
! Examples
!
! - [test 15](|base|ReallocateUtility/examples/Reallocate_test_15.F90)
! - [test 27](|base|ReallocateUtility/examples/Reallocate_test_27.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int64_R7(mat, i1, i2, i3, i4, i5, &
                                             i6, i7, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6, i7
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R7

  MODULE PURE SUBROUTINE Reallocate_Int64_R7b(mat, s, isExpand, expandFactor)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 7 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int64_R7b

  MODULE PURE SUBROUTINE Reallocate_Int32_R7(mat, i1, i2, i3, i4, i5, i6, &
                                             i7, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: i1, i2, i3, i4, i5, i6, i7
    !! required size of each dimension
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R7

  MODULE PURE SUBROUTINE Reallocate_Int32_R7b(mat, s, isExpand, expandFactor)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: mat(:, :, :, :, :, :, :)
    !! array to allocate or reallocate
    INTEGER(I4B), INTENT(IN) :: s(:)
    !! required shape. Only the first 7 entries count.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, a dimension that is large enough keeps its size.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a dimension that is too small grows to its requested size
    !! times `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R7b
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates up to six integer vectors.
!
! Allocates or reallocates up to six integer vectors in one call.
! The routine always needs `vec1` and `vec2`.
! The vectors `vec3` to `vec6` are optional.
! Each vector has a required size in the argument with the same
! number: `n1` for `vec1`, `n2` for `vec2`, and so on.
!
! Each vector follows these rules on its own.
!
! 1. If the vector is not allocated, the routine allocates it with its
!    required size. It ignores `expandFactor`.
! 2. If the vector is allocated and `isExpand` is absent or `.FALSE.`,
!    the routine reallocates it when its size differs.
! 3. If `isExpand` is `.TRUE.` and the vector is too small, the routine
!    reallocates it with the required size times `expandFactor`.
! 4. If `isExpand` is `.TRUE.` and the vector is large enough, the
!    routine keeps it.
!
! The routine sets the first `n1` entries of `vec1` to zero, and does
! the same for the other vectors.
! A reallocated vector is zero everywhere.
!
! @warning
! Give `n3` with `vec3`, and likewise for `vec4` to `vec6`. The routine
! does not check this. A missing size gives undefined results.
! @endwarning
!
! Examples
!
! - [test 16](|base|ReallocateUtility/examples/Reallocate_test_16.F90)
! - [test 20](|base|ReallocateUtility/examples/Reallocate_test_20.F90)
!   with `isExpand`
! - [test 22](|base|ReallocateUtility/examples/Reallocate_test_22.F90)
!   with `isExpand` and `expandFactor`
! - [test 31](|base|ReallocateUtility/examples/Reallocate_test_31.F90)
!   with an `expandFactor` that is too small or too large

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Int32_R1_6(vec1, n1, vec2, n2, vec3, &
                                               n3, vec4, n4, vec5, n5, vec6, &
                                               n6, isExpand, expandFactor)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: vec1(:), vec2(:)
    !! first and second vector to allocate or reallocate
    INTEGER(I4B), ALLOCATABLE, OPTIONAL, INTENT(INOUT) :: vec3(:), &
                                                          vec4(:), &
                                                          vec5(:), vec6(:)
    !! third to sixth vector to allocate or reallocate.
    !! A vector that is absent is not touched.
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! required sizes of `vec1` and `vec2`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: n3, n4, n5, n6
    !! required sizes of `vec3` to `vec6`.
    !! Give each size together with its vector.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps a vector that is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a vector that is too small gets its required size times
    !! `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Int32_R1_6
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates up to six real vectors.
!
! Allocates or reallocates up to six real vectors in one call.
! The routine always needs `vec1` and `vec2`.
! The vectors `vec3` to `vec6` are optional.
! Each vector has a required size in the argument with the same
! number: `n1` for `vec1`, `n2` for `vec2`, and so on.
! Versions exist for `REAL64` and `REAL32` vectors.
!
! Each vector follows these rules on its own.
!
! 1. If the vector is not allocated, the routine allocates it with its
!    required size. It ignores `expandFactor`.
! 2. If the vector is allocated and `isExpand` is absent or `.FALSE.`,
!    the routine reallocates it when its size differs.
! 3. If `isExpand` is `.TRUE.` and the vector is too small, the routine
!    reallocates it with the required size times `expandFactor`.
! 4. If `isExpand` is `.TRUE.` and the vector is large enough, the
!    routine keeps it.
!
! The routine sets the first `n1` entries of `vec1` to zero, and does
! the same for the other vectors.
! A reallocated vector is zero everywhere.
!
! @warning
! Give `n3` with `vec3`, and likewise for `vec4` to `vec6`. The routine
! does not check this. A missing size gives undefined results.
! @endwarning
!
! Examples
!
! - [test 17](|base|ReallocateUtility/examples/Reallocate_test_17.F90)
! - [test 28](|base|ReallocateUtility/examples/Reallocate_test_28.F90)
!   with `isExpand`

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_R1_6(vec1, n1, vec2, &
                                                n2, vec3, n3, vec4, n4, &
                                                vec5, n5, vec6, n6, &
                                                isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vec1(:), vec2(:)
    !! first and second vector to allocate or reallocate
    REAL(REAL64), ALLOCATABLE, OPTIONAL, INTENT(INOUT) :: vec3(:), &
                                                          vec4(:), &
                                                          vec5(:), vec6(:)
    !! third to sixth vector to allocate or reallocate.
    !! A vector that is absent is not touched.
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! required sizes of `vec1` and `vec2`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: n3, n4, n5, n6
    !! required sizes of `vec3` to `vec6`.
    !! Give each size together with its vector.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps a vector that is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a vector that is too small gets its required size times
    !! `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Real64_R1_6

  MODULE PURE SUBROUTINE Reallocate_Real32_R1_6(vec1, n1, vec2, &
                                                n2, vec3, n3, vec4, &
                                                n4, vec5, n5, vec6, &
                                                n6, isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vec1(:), vec2(:)
    !! first and second vector to allocate or reallocate
    REAL(REAL32), ALLOCATABLE, OPTIONAL, INTENT(INOUT) :: vec3(:), &
                                                          vec4(:), &
                                                          vec5(:), vec6(:)
    !! third to sixth vector to allocate or reallocate.
    !! A vector that is absent is not touched.
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! required sizes of `vec1` and `vec2`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: n3, n4, n5, n6
    !! required sizes of `vec3` to `vec6`.
    !! Give each size together with its vector.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if `.TRUE.`, the routine keeps a vector that is large enough.
    !! Default is `.FALSE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! a vector that is too small gets its required size times
    !! `expandFactor`. Used only if `isExpand` is `.TRUE.`.
    !! Default is 1.
  END SUBROUTINE Reallocate_Real32_R1_6
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates the three vectors of a CSR matrix.
!
! Reallocates the real vector `A` and the integer vectors `IA` and
! `JA` in one call.
! This suits the value, row-pointer and column-index vectors of a CSR
! matrix. The old values are not kept.
!
! Each vector is treated on its own, with `n` the requested size
! (`nA`, `nIA` or `nJA`).
!
! 1. A vector that is not allocated is allocated with exactly `n`
!    entries. `expandFactor` is not used.
! 2. If `isExpand` is false or absent, an allocated vector is
!    reallocated only when its size is not `n`.
! 3. If `isExpand` is true, an allocated vector is kept when it has at
!    least `n` entries. Otherwise it is reallocated with
!    `n * expandFactor` entries.
! 4. The first `n` entries of each vector are set to zero. A newly
!    allocated vector is zero everywhere.
!
! @note
! A kept vector can be larger than `n`. Its entries after the first
! `n` are not changed.
! @endnote
!
! Examples
!
! - [test 18](|base|ReallocateUtility/examples/Reallocate_test_18.F90)
! - [test 21](|base|ReallocateUtility/examples/Reallocate_test_21.F90)
!   with `isExpand` and `expandFactor`
! - [test 28](|base|ReallocateUtility/examples/Reallocate_test_28.F90)
!
! See also: [[Reallocate_Real64_AI]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_AIJ(A, nA, IA, nIA, JA, nJA, &
                                               isExpand, expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! real vector, `SIZE(A) = nA` on return unless `isExpand` keeps a
    !! larger one
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IA(:), JA(:)
    !! integer vectors, sizes `nIA` and `nJA` on return unless
    !! `isExpand` keeps larger ones
    INTEGER(I4B), INTENT(IN) :: nA, nIA, nJA
    !! requested sizes of `A`, `IA` and `JA`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true, a vector that is large enough is kept; default `.FALSE.`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! new size is `n * expandFactor` when a vector must grow; used only
    !! if `isExpand` is true; default 1
  END SUBROUTINE Reallocate_Real64_AIJ

  MODULE PURE SUBROUTINE Reallocate_Real32_AIJ(A, nA, IA, nIA, JA, nJA, &
                                               isExpand, expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! real vector, `SIZE(A) = nA` on return unless `isExpand` keeps a
    !! larger one
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IA(:), JA(:)
    !! integer vectors, sizes `nIA` and `nJA` on return unless
    !! `isExpand` keeps larger ones
    INTEGER(I4B), INTENT(IN) :: nA, nIA, nJA
    !! requested sizes of `A`, `IA` and `JA`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true, a vector that is large enough is kept; default `.FALSE.`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! new size is `n * expandFactor` when a vector must grow; used only
    !! if `isExpand` is true; default 1
  END SUBROUTINE Reallocate_Real32_AIJ
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                                                  Reallocate
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-05
! summary: Allocates or reallocates a real vector and an integer vector.
!
! Reallocates the real vector `A` and the integer vector `IA` in one
! call. The old values are not kept.
!
! Each vector is treated on its own, with `n` the requested size
! (`nA` or `nIA`).
!
! 1. A vector that is not allocated is allocated with exactly `n`
!    entries. `expandFactor` is not used.
! 2. If `isExpand` is false or absent, an allocated vector is
!    reallocated only when its size is not `n`.
! 3. If `isExpand` is true, an allocated vector is kept when it has at
!    least `n` entries. Otherwise it is reallocated with
!    `n * expandFactor` entries.
! 4. The first `n` entries of each vector are set to zero. A newly
!    allocated vector is zero everywhere.
!
! @note
! A kept vector can be larger than `n`. Its entries after the first
! `n` are not changed.
! @endnote
!
! Examples
!
! - [test 19](|base|ReallocateUtility/examples/Reallocate_test_19.F90)
! - [test 21](|base|ReallocateUtility/examples/Reallocate_test_21.F90)
!   with `isExpand` and `expandFactor`
! - [test 28](|base|ReallocateUtility/examples/Reallocate_test_28.F90)
!
! See also: [[Reallocate_Real64_AIJ]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE Reallocate_Real64_AI(A, nA, IA, nIA, isExpand, &
                                              expandFactor)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! real vector, `SIZE(A) = nA` on return unless `isExpand` keeps a
    !! larger one
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IA(:)
    !! integer vector, `SIZE(IA) = nIA` on return unless `isExpand`
    !! keeps a larger one
    INTEGER(I4B), INTENT(IN) :: nA, nIA
    !! requested sizes of `A` and `IA`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true, a vector that is large enough is kept; default `.FALSE.`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! new size is `n * expandFactor` when a vector must grow; used only
    !! if `isExpand` is true; default 1
  END SUBROUTINE Reallocate_Real64_AI

  MODULE PURE SUBROUTINE Reallocate_Real32_AI(A, nA, IA, nIA, isExpand, &
                                              expandFactor)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! real vector, `SIZE(A) = nA` on return unless `isExpand` keeps a
    !! larger one
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: IA(:)
    !! integer vector, `SIZE(IA) = nIA` on return unless `isExpand`
    !! keeps a larger one
    INTEGER(I4B), INTENT(IN) :: nA, nIA
    !! requested sizes of `A` and `IA`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isExpand
    !! if true, a vector that is large enough is kept; default `.FALSE.`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: expandFactor
    !! new size is `n * expandFactor` when a vector must grow; used only
    !! if `isExpand` is true; default 1
  END SUBROUTINE Reallocate_Real32_AI
END INTERFACE Reallocate

END MODULE ReallocateUtility
