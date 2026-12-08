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
! summary: Swap two variables, or permute the indices of an array.
!
! This module has two generic subroutines, `Swap` and `Swap_`.
!
! `Swap(a, b)` exchanges the values of `a` and `b`.
! It works for scalars, vectors and matrices.
! The types are integer (`INT8`, `INT16`, `INT32`, `INT64`),
! real (`REAL32`, `REAL64`) and complex (`DFPC`).
!
! `Swap(a, b, mask)` exchanges the values only where `mask` is true.
! It works for integer and real scalars, vectors and matrices.
!
! `Swap(a, b, i1, i2, ...)` allocates the array `a` and fills it with
! `b` after a permutation of its indices.
! Dimension `k` of `a` runs along dimension `ik` of `b`.
! For a rank-2 array, `(i1, i2) = (2, 1)` gives the transpose.
! It works for real arrays of rank 2, 3 and 4.
!
! `Swap_(a, b, i1, i2, ...)` does the same without allocating `a`.
!
! @note
! With `USE_BLAS95`, the real and complex vector versions are not
! compiled. The generic `Swap` then contains `SWAP` of `F95_BLAS`.
! It needs vectors of the same size.
! @endnote
!
! @note
! The `INT128` versions exist only with the preprocessor flag
! `USE_Int128`.
! @endnote

MODULE SwapUtility
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: DFPC
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: I4B

#ifdef USE_BLAS95
USE F95_BLAS, ONLY: SWAP
#endif

IMPLICIT NONE

PRIVATE

PUBLIC :: Swap
PUBLIC :: Swap_

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Swap two scalars.
!
! Exchanges the values of the scalars `a` and `b`.
! It works for integer (`INT8`, `INT16`, `INT32`, `INT64`),
! real (`REAL32`, `REAL64`) and complex (`DFPC`) scalars.
! `a` and `b` must have the same type and kind.
!
! Formula:
!   $$(a, b) \leftarrow (b, a)$$
!
! Examples
!
! - [test 1](|base|Utility/examples/Swap_test_1.F90)
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap
  MODULE PURE SUBROUTINE Swap_Int8(a, b)
    INTEGER(INT8), INTENT(INOUT) :: a, b
    !! values to exchange
  END SUBROUTINE Swap_Int8

  MODULE PURE SUBROUTINE Swap_Int16(a, b)
    INTEGER(INT16), INTENT(INOUT) :: a, b
    !! values to exchange
  END SUBROUTINE Swap_Int16

  MODULE PURE SUBROUTINE Swap_Int32(a, b)
    INTEGER(INT32), INTENT(INOUT) :: a, b
    !! values to exchange
  END SUBROUTINE Swap_Int32

  MODULE PURE SUBROUTINE Swap_Int64(a, b)
    INTEGER(INT64), INTENT(INOUT) :: a, b
    !! values to exchange
  END SUBROUTINE Swap_Int64

  MODULE PURE SUBROUTINE Swap_r32(a, b)
    REAL(REAL32), INTENT(INOUT) :: a, b
    !! values to exchange
  END SUBROUTINE Swap_r32

  MODULE PURE SUBROUTINE Swap_r64(a, b)
    REAL(REAL64), INTENT(INOUT) :: a, b
    !! values to exchange
  END SUBROUTINE Swap_r64

  MODULE PURE SUBROUTINE Swap_c(a, b)
    COMPLEX(DFPC), INTENT(INOUT) :: a, b
    !! values to exchange
  END SUBROUTINE Swap_c
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Swap two vectors.
!
! Exchanges the entries of the vectors `a` and `b`.
!
! It works for integer (`INT8`, `INT16`, `INT32`, `INT64`), real
! (`REAL32`, `REAL64`) and complex (`DFPC`) vectors.
!
! @note
! `a` and `b` should have the same size. If they differ, the routine
! exchanges only the first `MIN(SIZE(a), SIZE(b))` entries.
! @endnote
!
! @warning
! With `USE_BLAS95`, the real and complex versions are not compiled.
! The generic `Swap` then calls `SWAP` of `F95_BLAS`.
! It exchanges `SIZE(a)` entries and does not check `SIZE(b)`.
! @endwarning
!
! Formula:
!   $$(a_i, b_i) \leftarrow (b_i, a_i), \quad i = 1, \dots, n$$
!
! Examples
!
! - [test 2](|base|Utility/examples/Swap_test_2.F90)
! - [test 10](|base|Utility/examples/Swap_test_10.F90)
!   with vectors of different sizes
! - [test 11](|base|Utility/examples/Swap_test_11.F90)
!   with empty vectors and array sections
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap
  MODULE PURE SUBROUTINE Swap_Int8v(a, b)
    INTEGER(INT8), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int8v

  MODULE PURE SUBROUTINE Swap_Int16v(a, b)
    INTEGER(INT16), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int16v

  MODULE PURE SUBROUTINE Swap_Int32v(a, b)
    INTEGER(INT32), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int32v

  MODULE PURE SUBROUTINE Swap_Int64v(a, b)
    INTEGER(INT64), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int64v

#ifdef USE_Int128
  MODULE PURE SUBROUTINE Swap_Int128v(a, b)
    INTEGER(INT128), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int128v
#endif

#ifndef USE_BLAS95
  MODULE PURE SUBROUTINE Swap_r32v(a, b)
    REAL(REAL32), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_r32v

  MODULE PURE SUBROUTINE Swap_r64v(a, b)
    REAL(REAL64), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_r64v

  MODULE PURE SUBROUTINE Swap_cv(a, b)
    COMPLEX(DFPC), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_cv
#endif
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Swap two matrices.
!
! Exchanges the entries of the matrices `a` and `b`.
!
! It works for integer (`INT8`, `INT16`, `INT32`, `INT64`), real
! (`REAL32`, `REAL64`) and complex (`DFPC`) matrices.
!
! @note
! `a` and `b` should have the same shape. If they differ, the routine
! exchanges only the common block. Its size is
! `MIN(SIZE(a, k), SIZE(b, k))` for `k = 1, 2`.
! @endnote
!
! Formula:
!   $$(a_{ij}, b_{ij}) \leftarrow (b_{ij}, a_{ij})$$
!
! Examples
!
! - [test 3](|base|Utility/examples/Swap_test_3.F90)
! - [test 10](|base|Utility/examples/Swap_test_10.F90)
!   with matrices of different shapes
! - [test 12](|base|Utility/examples/Swap_test_12.F90)
!   with matrices of different shapes and an empty matrix
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap
  MODULE PURE SUBROUTINE Swap_Int8m(a, b)
    INTEGER(INT8), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int8m

  MODULE PURE SUBROUTINE Swap_Int16m(a, b)
    INTEGER(INT16), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int16m

  MODULE PURE SUBROUTINE Swap_Int32m(a, b)
    INTEGER(INT32), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int32m

  MODULE PURE SUBROUTINE Swap_Int64m(a, b)
    INTEGER(INT64), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int64m

#ifdef USE_Int128
  MODULE PURE SUBROUTINE Swap_Int128m(a, b)
    INTEGER(Int128), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_Int128m
#endif

  MODULE PURE SUBROUTINE Swap_r32m(a, b)
    REAL(REAL32), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_r32m

  MODULE PURE SUBROUTINE Swap_r64m(a, b)
    REAL(REAL64), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_r64m

  MODULE PURE SUBROUTINE Swap_cm(a, b)
    COMPLEX(DFPC), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, on return `a` holds the old `b` and
    !! `b` holds the old `a`
  END SUBROUTINE Swap_cm
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Swap two scalars if a mask is true.
!
! Exchanges the values of the scalars `a` and `b` if `mask` is true.
! If `mask` is false, `a` and `b` do not change.
!
! It works for integer (`INT8`, `INT16`, `INT32`, `INT64`) and real
! (`REAL32`, `REAL64`) scalars.
! No complex version exists.
!
! A common use is `CALL Swap(a, b, a .LT. b)`.
! It puts the larger value in `a`.
!
! Formula:
!   $$(a, b) \leftarrow \begin{cases}
!     (b, a), & \text{if mask} \\
!     (a, b), & \text{otherwise}
!   \end{cases}$$
!
! Examples
!
! - [test 4](|base|Utility/examples/Swap_test_4.F90)
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap
  MODULE PURE SUBROUTINE masked_Swap_Int8s(a, b, mask)
    INTEGER(INT8), INTENT(INOUT) :: a, b
    !! values to exchange
    LOGICAL(LGT), INTENT(IN) :: mask
    !! the routine exchanges the values only if `mask` is true
  END SUBROUTINE masked_Swap_Int8s

  MODULE PURE SUBROUTINE masked_Swap_Int16s(a, b, mask)
    INTEGER(INT16), INTENT(INOUT) :: a, b
    !! values to exchange
    LOGICAL(LGT), INTENT(IN) :: mask
    !! the routine exchanges the values only if `mask` is true
  END SUBROUTINE masked_Swap_Int16s

  MODULE PURE SUBROUTINE masked_Swap_Int32s(a, b, mask)
    INTEGER(INT32), INTENT(INOUT) :: a, b
    !! values to exchange
    LOGICAL(LGT), INTENT(IN) :: mask
    !! the routine exchanges the values only if `mask` is true
  END SUBROUTINE masked_Swap_Int32s

  MODULE PURE SUBROUTINE masked_Swap_Int64s(a, b, mask)
    INTEGER(INT64), INTENT(INOUT) :: a, b
    !! values to exchange
    LOGICAL(LGT), INTENT(IN) :: mask
    !! the routine exchanges the values only if `mask` is true
  END SUBROUTINE masked_Swap_Int64s

#ifdef USE_Int128
  MODULE PURE SUBROUTINE masked_Swap_Int128s(a, b, mask)
    INTEGER(Int128), INTENT(INOUT) :: a, b
    !! values to exchange
    LOGICAL(LGT), INTENT(IN) :: mask
    !! the routine exchanges the values only if `mask` is true
  END SUBROUTINE masked_Swap_Int128s
#endif

  MODULE PURE SUBROUTINE masked_Swap_r32s(a, b, mask)
    REAL(REAL32), INTENT(INOUT) :: a, b
    !! values to exchange
    LOGICAL(LGT), INTENT(IN) :: mask
    !! the routine exchanges the values only if `mask` is true
  END SUBROUTINE masked_Swap_r32s

  MODULE PURE SUBROUTINE masked_Swap_r64s(a, b, mask)
    REAL(REAL64), INTENT(INOUT) :: a, b
    !! values to exchange
    LOGICAL(LGT), INTENT(IN) :: mask
    !! the routine exchanges the values only if `mask` is true
  END SUBROUTINE masked_Swap_r64s
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Swap the entries of two vectors where a mask is true.
!
! Exchanges `a(i)` and `b(i)` where `mask(i)` is true.
! The other entries do not change.
!
! It works for integer (`INT8`, `INT16`, `INT32`, `INT64`) and real
! (`REAL32`, `REAL64`) vectors.
! No complex version exists.
!
! @note
! `a`, `b` and `mask` must have the same size. The routine does not
! check this.
! @endnote
!
! Formula:
!   $$(a_i, b_i) \leftarrow (b_i, a_i) \quad \text{if } m_i$$
!
! Examples
!
! - [test 5](|base|Utility/examples/Swap_test_5.F90)
! - [test 11](|base|Utility/examples/Swap_test_11.F90)
!   with a mask that is true everywhere
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap
  MODULE PURE SUBROUTINE masked_Swap_Int8v(a, b, mask)
    INTEGER(INT8), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, same size as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! the routine exchanges entries `i` where `mask(i)` is true
  END SUBROUTINE masked_Swap_Int8v

  MODULE PURE SUBROUTINE masked_Swap_Int16v(a, b, mask)
    INTEGER(INT16), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, same size as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! the routine exchanges entries `i` where `mask(i)` is true
  END SUBROUTINE masked_Swap_Int16v

  MODULE PURE SUBROUTINE masked_Swap_Int32v(a, b, mask)
    INTEGER(INT32), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, same size as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! the routine exchanges entries `i` where `mask(i)` is true
  END SUBROUTINE masked_Swap_Int32v

  MODULE PURE SUBROUTINE masked_Swap_Int64v(a, b, mask)
    INTEGER(INT64), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, same size as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! the routine exchanges entries `i` where `mask(i)` is true
  END SUBROUTINE masked_Swap_Int64v

#ifdef USE_Int128
  MODULE PURE SUBROUTINE masked_Swap_Int128v(a, b, mask)
    INTEGER(Int128), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, same size as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! the routine exchanges entries `i` where `mask(i)` is true
  END SUBROUTINE masked_Swap_Int128v
#endif

  MODULE PURE SUBROUTINE masked_Swap_r32v(a, b, mask)
    REAL(REAL32), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, same size as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! the routine exchanges entries `i` where `mask(i)` is true
  END SUBROUTINE masked_Swap_r32v

  MODULE PURE SUBROUTINE masked_Swap_r64v(a, b, mask)
    REAL(REAL64), INTENT(INOUT) :: a(:), b(:)
    !! vectors to exchange, same size as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! the routine exchanges entries `i` where `mask(i)` is true
  END SUBROUTINE masked_Swap_r64v
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-06-27
! summary: Swap the entries of two matrices where a mask is true.
!
! Exchanges `a(i, j)` and `b(i, j)` where `mask(i, j)` is true.
! The other entries do not change.
!
! It works for integer (`INT8`, `INT16`, `INT32`, `INT64`) and real
! (`REAL32`, `REAL64`) matrices.
! No complex version exists.
!
! @note
! `a`, `b` and `mask` must have the same shape. The routine does not
! check this.
! @endnote
!
! Formula:
!   $$(a_{ij}, b_{ij}) \leftarrow (b_{ij}, a_{ij}) \quad
!     \text{if } m_{ij}$$
!
! Examples
!
! - [test 6](|base|Utility/examples/Swap_test_6.F90)
! - [test 11](|base|Utility/examples/Swap_test_11.F90)
!   with masks that are true or false everywhere
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap
  MODULE PURE SUBROUTINE masked_Swap_Int8m(a, b, mask)
    INTEGER(INT8), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, same shape as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:, :)
    !! the routine exchanges entries `(i, j)` where `mask(i, j)` is true
  END SUBROUTINE masked_Swap_Int8m

  MODULE PURE SUBROUTINE masked_Swap_Int16m(a, b, mask)
    INTEGER(INT16), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, same shape as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:, :)
    !! the routine exchanges entries `(i, j)` where `mask(i, j)` is true
  END SUBROUTINE masked_Swap_Int16m

  MODULE PURE SUBROUTINE masked_Swap_Int32m(a, b, mask)
    INTEGER(INT32), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, same shape as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:, :)
    !! the routine exchanges entries `(i, j)` where `mask(i, j)` is true
  END SUBROUTINE masked_Swap_Int32m

  MODULE PURE SUBROUTINE masked_Swap_Int64m(a, b, mask)
    INTEGER(INT64), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, same shape as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:, :)
    !! the routine exchanges entries `(i, j)` where `mask(i, j)` is true
  END SUBROUTINE masked_Swap_Int64m

#ifdef USE_Int128
  MODULE PURE SUBROUTINE masked_Swap_Int128m(a, b, mask)
    INTEGER(Int128), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, same shape as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:, :)
    !! the routine exchanges entries `(i, j)` where `mask(i, j)` is true
  END SUBROUTINE masked_Swap_Int128m
#endif

  MODULE PURE SUBROUTINE masked_Swap_r32m(a, b, mask)
    REAL(REAL32), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, same shape as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:, :)
    !! the routine exchanges entries `(i, j)` where `mask(i, j)` is true
  END SUBROUTINE masked_Swap_r32m

  MODULE PURE SUBROUTINE masked_Swap_r64m(a, b, mask)
    REAL(REAL64), INTENT(INOUT) :: a(:, :), b(:, :)
    !! matrices to exchange, same shape as `mask`
    LOGICAL(LGT), INTENT(IN) :: mask(:, :)
    !! the routine exchanges entries `(i, j)` where `mask(i, j)` is true
  END SUBROUTINE masked_Swap_r64m
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-20
! summary: Permute the indices of a rank-2 real array.
!
! Allocates `a` and fills it with `b` after a permutation of its
! indices.
!
! Dimension 1 of `a` runs along dimension `i1` of `b`.
! Dimension 2 of `a` runs along dimension `i2` of `b`.
! The shape of `a` is `(s(i1), s(i2))`, where `s = SHAPE(b)`.
! The routine does not change `b`.
!
! - `(i1, i2) = (1, 2)` gives `a = b`.
! - `(i1, i2) = (2, 1)` gives `a = TRANSPOSE(b)`.
!
! If `i1` or `i2` is not 1 or 2, or if `i1 = i2`, then `a` is a copy
! of `b`.
!
! It works for `REAL32` and `REAL64`.
! Use `Swap_` if `a` is already allocated.
!
! Formula:
!   $$a(p_{i_1}, p_{i_2}) = b(p_1, p_2), \quad
!     \mathbf{p} = (i, j)$$
!
! Examples
!
! - [test 7](|base|Utility/examples/Swap_test_7.F90)
!   with identity, transpose, repeated and out-of-range indices
! - [test 13](|base|Utility/examples/Swap_test_13.F90)
!   with a permutation followed by its inverse
!
! See also: [[SwapUtility:Swap_]]

INTERFACE Swap
  MODULE PURE SUBROUTINE Swap_index1(a, b, i1, i2)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: a(:, :)
    !! result, allocated to the shape `(s(i1), s(i2))`
    REAL(REAL32), INTENT(IN) :: b(:, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 or 2
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 or 2
  END SUBROUTINE Swap_index1

  MODULE PURE SUBROUTINE Swap_index2(a, b, i1, i2)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: a(:, :)
    !! result, allocated to the shape `(s(i1), s(i2))`
    REAL(REAL64), INTENT(IN) :: b(:, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 or 2
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 or 2
  END SUBROUTINE Swap_index2
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                              Swap_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-20
! summary: Permute the indices of a rank-2 real array without allocation.
!
! Fills `a` with `b` after a permutation of its indices.
! This does the same as `Swap(a, b, i1, i2)`, but it does not
! allocate `a`.
!
! Dimension 1 of `a` runs along dimension `i1` of `b`.
! Dimension 2 of `a` runs along dimension `i2` of `b`.
! The routine writes only the leading block `a(1:s(i1), 1:s(i2))`,
! where `s = SHAPE(b)`.
! It does not change the other entries of `a`.
!
! It works for `REAL32` and `REAL64`.
!
! @warning
! The routine checks nothing. `(i1, i2)` must be `(1, 2)` or `(2, 1)`.
! `SIZE(a, 1)` must be at least `s(i1)`, and `SIZE(a, 2)` at least
! `s(i2)`.
! Other values give wrong results or an out-of-bounds write.
! @endwarning
!
! Formula:
!   $$a(p_{i_1}, p_{i_2}) = b(p_1, p_2), \quad
!     \mathbf{p} = (i, j)$$
!
! Examples
!
! - [test 1](|base|Utility/examples/Swap__test_1.F90)
! - [test 4](|base|Utility/examples/Swap__test_4.F90)
!   with a larger `a`
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap_
  MODULE PURE SUBROUTINE Swap_index_1(a, b, i1, i2)
    REAL(REAL32), INTENT(INOUT) :: a(:, :)
    !! result, the leading block holds the permuted `b`
    REAL(REAL32), INTENT(IN) :: b(:, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 or 2
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 or 2
  END SUBROUTINE Swap_index_1

  MODULE PURE SUBROUTINE Swap_index_2(a, b, i1, i2)
    REAL(REAL64), INTENT(INOUT) :: a(:, :)
    !! result, the leading block holds the permuted `b`
    REAL(REAL64), INTENT(IN) :: b(:, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 or 2
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 or 2
  END SUBROUTINE Swap_index_2
END INTERFACE Swap_

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-20
! summary: Permute the indices of a rank-3 real array.
!
! Allocates `a` and fills it with `b` after a permutation of its
! indices.
!
! Dimension `k` of `a` runs along dimension `ik` of `b`.
! For example, `(i1, i2, i3) = (1, 3, 2)` gives
! `a(i, k, j) = b(i, j, k)`.
! The shape of `a` is `(s(i1), s(i2), s(i3))`, where `s = SHAPE(b)`.
! The routine does not change `b`.
!
! If any of `i1`, `i2`, `i3` is outside `1..3`, then `a` is a copy
! of `b`.
!
! It works for `REAL32` and `REAL64`.
! Use `Swap_` if `a` is already allocated.
!
! @warning
! `(i1, i2, i3)` must be a permutation of `(1, 2, 3)`.
! The routine does not check for repeated indices.
! A repeated index gives wrong values without an error.
! @endwarning
!
! Formula:
!   $$a(p_{i_1}, p_{i_2}, p_{i_3}) = b(p_1, p_2, p_3), \quad
!     \mathbf{p} = (i, j, k)$$
!
! Examples
!
! - [test 8](|base|Utility/examples/Swap_test_8.F90)
!   with four permutations and an index out of range
! - [test 13](|base|Utility/examples/Swap_test_13.F90)
!   with all permutations and their inverses
!
! See also: [[SwapUtility:Swap_]]

INTERFACE Swap
  MODULE PURE SUBROUTINE Swap_index3(a, b, i1, i2, i3)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: a(:, :, :)
    !! result, allocated to the shape `(s(i1), s(i2), s(i3))`
    REAL(REAL32), INTENT(IN) :: b(:, :, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 3
  END SUBROUTINE Swap_index3

  MODULE PURE SUBROUTINE Swap_index4(a, b, i1, i2, i3)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: a(:, :, :)
    !! result, allocated to the shape `(s(i1), s(i2), s(i3))`
    REAL(REAL64), INTENT(IN) :: b(:, :, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 3
  END SUBROUTINE Swap_index4
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                              Swap_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-20
! summary: Permute the indices of a rank-3 real array without allocation.
!
! Fills `a` with `b` after a permutation of its indices.
! This does the same as `Swap(a, b, i1, i2, i3)`, but it does not
! allocate `a`.
!
! Dimension `k` of `a` runs along dimension `ik` of `b`.
! The routine writes only the leading block
! `a(1:s(i1), 1:s(i2), 1:s(i3))`, where `s = SHAPE(b)`.
! It does not change the other entries of `a`.
!
! It works for `REAL32` and `REAL64`.
!
! @warning
! The routine checks nothing. `(i1, i2, i3)` must be a permutation of
! `(1, 2, 3)`, and `SIZE(a, k)` must be at least `s(ik)`.
! Other values give wrong results or an out-of-bounds access.
! @endwarning
!
! Formula:
!   $$a(p_{i_1}, p_{i_2}, p_{i_3}) = b(p_1, p_2, p_3), \quad
!     \mathbf{p} = (i, j, k)$$
!
! Examples
!
! - [test 2](|base|Utility/examples/Swap__test_2.F90)
!   with `Swap_` and `Swap` giving the same result
! - [test 4](|base|Utility/examples/Swap__test_4.F90)
!   with a larger `a`
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap_
  MODULE PURE SUBROUTINE Swap_index_3(a, b, i1, i2, i3)
    REAL(REAL32), INTENT(INOUT) :: a(:, :, :)
    !! result, the leading block holds the permuted `b`
    REAL(REAL32), INTENT(IN) :: b(:, :, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 3
  END SUBROUTINE Swap_index_3

  MODULE PURE SUBROUTINE Swap_index_4(a, b, i1, i2, i3)
    REAL(REAL64), INTENT(INOUT) :: a(:, :, :)
    !! result, the leading block holds the permuted `b`
    REAL(REAL64), INTENT(IN) :: b(:, :, :)
    !! input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 3
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 3
  END SUBROUTINE Swap_index_4
END INTERFACE Swap_

!----------------------------------------------------------------------------
!                                                               Swap@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-20
! summary: Permute the indices of a rank-4 real array.
!
! Permutes the four indices of the rank-4 array `b` and stores the
! result in `a`.
! Dimension `k` of `a` runs along dimension `ik` of `b`.
! For `(i1, i2, i3, i4) = (4, 3, 2, 1)`, the result is
! `a(l, k, j, i) = b(i, j, k, l)`.
!
! The routine allocates `a` with the shape
! `(s(i1), s(i2), s(i3), s(i4))`, where `s = SHAPE(b)`.
! It does not change `b`.
! It works for `REAL32` and `REAL64` arrays.
! If `a` is already allocated, use [[SwapUtility:Swap_]].
!
! @note
! The routine does not check the indices.
! `(i1, i2, i3, i4)` must be a permutation of `(1, 2, 3, 4)`.
! An index outside 1 to 4 gives an out-of-bounds access.
! A repeated index gives wrong values.
! @endnote
!
! Formula:
!   $$a(p_{i_1}, p_{i_2}, p_{i_3}, p_{i_4}) = b(p_1, p_2, p_3, p_4),
!     \quad \mathbf{p} = (i, j, k, l)$$
!
! Examples
!
! - [test 9](|base|Utility/examples/Swap_test_9.F90)
! - [test 13](|base|Utility/examples/Swap_test_13.F90)
!
! See also: [[SwapUtility:Swap_]]

INTERFACE Swap
  MODULE PURE SUBROUTINE Swap_index5(a, b, i1, i2, i3, i4)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: a(:, :, :, :)
    !! the result, allocated with shape `(s(i1), s(i2), s(i3), s(i4))`
    REAL(REAL64), INTENT(IN) :: b(:, :, :, :)
    !! the input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i4
    !! dimension of `b` along which dimension 4 of `a` runs, 1 to 4
  END SUBROUTINE Swap_index5

  MODULE PURE SUBROUTINE Swap_index6(a, b, i1, i2, i3, i4)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: a(:, :, :, :)
    !! the result, allocated with shape `(s(i1), s(i2), s(i3), s(i4))`
    REAL(REAL32), INTENT(IN) :: b(:, :, :, :)
    !! the input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i4
    !! dimension of `b` along which dimension 4 of `a` runs, 1 to 4
  END SUBROUTINE Swap_index6
END INTERFACE Swap

!----------------------------------------------------------------------------
!                                                              Swap_@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-20
! summary: Permute the indices of a rank-4 real array without allocation.
!
! Permutes the four indices of the rank-4 array `b` and stores the
! result in `a`.
! It does the same as [[SwapUtility:Swap]], but it does not allocate `a`.
!
! Dimension `k` of `a` runs along dimension `ik` of `b`.
! The routine writes only the block `a(1:s(i1), ..., 1:s(i4))`,
! where `s = SHAPE(b)`.
! It leaves the other entries of `a` unchanged.
! It works for `REAL32` and `REAL64` arrays.
!
! @note
! `a` must be large enough: `SIZE(a, k) >= s(ik)`.
! The routine does not check this.
! @endnote
!
! @note
! `(i1, i2, i3, i4)` must be a permutation of `(1, 2, 3, 4)`.
! The routine does not check the indices.
! Other values give wrong results or an out-of-bounds access.
! @endnote
!
! Formula:
!   $$a(p_{i_1}, p_{i_2}, p_{i_3}, p_{i_4}) = b(p_1, p_2, p_3, p_4),
!     \quad \mathbf{p} = (i, j, k, l)$$
!
! Examples
!
! - [test 3](|base|Utility/examples/Swap__test_3.F90)
! - [test 4](|base|Utility/examples/Swap__test_4.F90)
!
! See also: [[SwapUtility:Swap]]

INTERFACE Swap_
  MODULE PURE SUBROUTINE Swap_index_5(a, b, i1, i2, i3, i4)
    REAL(REAL32), INTENT(INOUT) :: a(:, :, :, :)
    !! the result, large enough to hold `(s(i1), s(i2), s(i3), s(i4))`
    REAL(REAL32), INTENT(IN) :: b(:, :, :, :)
    !! the input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i4
    !! dimension of `b` along which dimension 4 of `a` runs, 1 to 4
  END SUBROUTINE Swap_index_5

  MODULE PURE SUBROUTINE Swap_index_6(a, b, i1, i2, i3, i4)
    REAL(REAL64), INTENT(INOUT) :: a(:, :, :, :)
    !! the result, large enough to hold `(s(i1), s(i2), s(i3), s(i4))`
    REAL(REAL64), INTENT(IN) :: b(:, :, :, :)
    !! the input array, not changed
    INTEGER(I4B), INTENT(IN) :: i1
    !! dimension of `b` along which dimension 1 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i2
    !! dimension of `b` along which dimension 2 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i3
    !! dimension of `b` along which dimension 3 of `a` runs, 1 to 4
    INTEGER(I4B), INTENT(IN) :: i4
    !! dimension of `b` along which dimension 4 of `a` runs, 1 to 4
  END SUBROUTINE Swap_index_6
END INTERFACE Swap_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE SwapUtility
