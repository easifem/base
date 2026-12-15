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
! date: 2024-04-11
! summary: Methods to append to, join and expand vectors and matrices
!
! This module provides the generic procedures `Append`, `Expand`,
! `ColConcat` and `RowConcat`, and the operators `.Append.`,
! `.ColConcat.` and `.RowConcat.`.
!
! - `Append` adds scalars or vectors at the end of a vector.
! - `Expand` adds values one by one to a vector that grows in blocks.
! - `ColConcat` and `RowConcat` join matrices by columns or by rows.
!
! `Append` and `.Append.` support only the kinds `INTEGER(I4B)` and
! `REAL(DFP)`. The other procedures support `INT8`, `INT16`, `INT32`,
! `INT64`, `REAL32` and `REAL64`.
!
MODULE AppendUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE
PRIVATE

PUBLIC :: ColConcat
PUBLIC :: OPERATOR(.ColConcat.)
PUBLIC :: RowConcat
PUBLIC :: OPERATOR(.RowConcat.)
PUBLIC :: Append
PUBLIC :: OPERATOR(.Append.)
PUBLIC :: Expand

!----------------------------------------------------------------------------
!                                                            Expand@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-07-23
! summary: Add values one by one to a vector that grows in blocks.
!
! Adds `val` at the end of `vec`.
! The vector grows by `chunk_size` entries when it is full.
! This avoids a reallocation for every added value.
!
! The specific procedures cover `INT8`, `INT16`, `INT32` and `INT64`
! integers and `REAL32` and `REAL64` reals.
!
! Use it in three steps.
!
! 1. Before the first call, set `n` to 0 if `vec` is unallocated.
!    Otherwise set `n` to `SIZE(vec)`.
! 2. Call `Expand` with `val` for each value to add.
!    `n` counts the values stored so far.
! 3. After the last value, call `Expand` with `finished=.TRUE.`.
!    This shrinks `vec` to size `n`.
!
! Without `val`, `vec` and `n` do not change, except for the shrink
! requested by `finished`.
!
! @note
! If `vec` is unallocated, `n` is reset to 1 when `val` is given.
! If no value was added, `finished` returns `vec` with size 0 and sets
! `n` to 0.
! @endnote
!
! A `chunk_size` less than 1 counts as 1.
!
! The lower bound of `vec` can have any value on entry.
! It becomes 1 when `vec` grows or when `finished` is true.
!
! Changes:
!   - 2026-12-12: `vec` can have a lower bound other than 1
!   - 2026-12-12: `vec` can be unallocated when `finished` is true
!   - 2026-12-12: a `chunk_size` less than 1 counts as 1
!
! Reference:
! https://github.com/jacobwilliams/fortran-csv-module/blob/master/src/
! `csv_utilities.f90`
!
! Examples
!
! - [test 1](|base|AppendUtility/examples/Expand_test_1.F90)
! - [test 2](|base|AppendUtility/examples/Expand_test_2.F90)
! - [test 3](|base|AppendUtility/examples/Expand_test_3.F90)
!   lower bound of `vec` is not 1
! - [test 4](|base|AppendUtility/examples/Expand_test_4.F90)
!   no value added, `chunk_size` less than 1
!
! See also: [[Append]]

INTERFACE Expand
  MODULE PURE SUBROUTINE expand_int8(vec, n, chunk_size, val, finished)
    INTEGER(INT8), ALLOCATABLE, INTENT(INOUT) :: vec(:)
    !! vector to extend; it can be unallocated on the first call
    INTEGER(I4B), INTENT(INOUT) :: n
    !! counter for last element added to `vec`.
    !! must be initialized to `size(vec)`
    !! (or 0 if not allocated) before first call
    INTEGER(I4B), INTENT(IN) :: chunk_size
    !! allocate `vec` in blocks of this size (>0)
    INTEGER(INT8), OPTIONAL, INTENT(IN) :: val
    !! the value to add to `vec`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
    !! set to true to return `vec`
    !! as its correct size (`n`)
  END SUBROUTINE expand_int8

  MODULE PURE SUBROUTINE expand_int16(vec, n, chunk_size, val, finished)
    INTEGER(INT16), ALLOCATABLE, INTENT(INOUT) :: vec(:)
    !! vector to extend; it can be unallocated on the first call
    INTEGER(I4B), INTENT(INOUT) :: n
    !! counter for last element added to `vec`.
    !! must be initialized to `size(vec)`
    !! (or 0 if not allocated) before first call
    INTEGER(I4B), INTENT(IN) :: chunk_size
    !! allocate `vec` in blocks of this size (>0)
    INTEGER(INT16), OPTIONAL, INTENT(IN) :: val
    !! the value to add to `vec`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
    !! set to true to return `vec`
    !! as its correct size (`n`)
  END SUBROUTINE expand_int16

  MODULE PURE SUBROUTINE expand_int32(vec, n, chunk_size, val, finished)
    INTEGER(INT32), ALLOCATABLE, INTENT(INOUT) :: vec(:)
    !! vector to extend; it can be unallocated on the first call
    INTEGER(I4B), INTENT(INOUT) :: n
    !! counter for last element added to `vec`.
    !! must be initialized to `size(vec)`
    !! (or 0 if not allocated) before first call
    INTEGER(I4B), INTENT(IN) :: chunk_size
    !! allocate `vec` in blocks of this size (>0)
    INTEGER(INT32), OPTIONAL, INTENT(IN) :: val
    !! the value to add to `vec`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
    !! set to true to return `vec`
    !! as its correct size (`n`)
  END SUBROUTINE expand_int32

  MODULE PURE SUBROUTINE expand_int64(vec, n, chunk_size, val, finished)
    INTEGER(INT64), ALLOCATABLE, INTENT(INOUT) :: vec(:)
    !! vector to extend; it can be unallocated on the first call
    INTEGER(I4B), INTENT(INOUT) :: n
    !! counter for last element added to `vec`.
    !! must be initialized to `size(vec)`
    !! (or 0 if not allocated) before first call
    INTEGER(I4B), INTENT(IN) :: chunk_size
    !! allocate `vec` in blocks of this size (>0)
    INTEGER(INT64), OPTIONAL, INTENT(IN) :: val
    !! the value to add to `vec`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
    !! set to true to return `vec`
    !! as its correct size (`n`)
  END SUBROUTINE expand_int64

  MODULE PURE SUBROUTINE expand_real32(vec, n, chunk_size, val, finished)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: vec(:)
    !! vector to extend; it can be unallocated on the first call
    INTEGER(I4B), INTENT(INOUT) :: n
    !! counter for last element added to `vec`.
    !! must be initialized to `size(vec)`
    !! (or 0 if not allocated) before first call
    INTEGER(I4B), INTENT(IN) :: chunk_size
    !! allocate `vec` in blocks of this size (>0)
    REAL(REAL32), OPTIONAL, INTENT(IN) :: val
    !! the value to add to `vec`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
    !! set to true to return `vec`
    !! as its correct size (`n`)
  END SUBROUTINE expand_real32

  MODULE PURE SUBROUTINE expand_real64(vec, n, chunk_size, val, finished)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: vec(:)
    !! vector to extend; it can be unallocated on the first call
    INTEGER(I4B), INTENT(INOUT) :: n
    !! counter for last element added to `vec`.
    !! must be initialized to `size(vec)`
    !! (or 0 if not allocated) before first call
    INTEGER(I4B), INTENT(IN) :: chunk_size
    !! allocate `vec` in blocks of this size (>0)
    REAL(REAL64), OPTIONAL, INTENT(IN) :: val
    !! the value to add to `vec`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: finished
    !! set to true to return `vec`
    !! as its correct size (`n`)
  END SUBROUTINE expand_real64
END INTERFACE Expand

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Append an integer scalar to the end of an integer vector.
!
! Adds `ENTRY` after the last entry of `A`.
!
! @note
! `A` can be unallocated on entry.
! It then becomes a vector of size 1.
! @endnote
!
! Examples
!
! - [test 1](|base|AppendUtility/examples/Append_test_1.F90)
! - [test 6](|base|AppendUtility/examples/Append_test_6.F90)
!
! See also: [[Append_1b]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_1a(A, ENTRY)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, ENTRY]`
    INTEGER(I4B), INTENT(IN) :: ENTRY
    !! value added at the end of `A`
  END SUBROUTINE Append_1a
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Append a real scalar to the end of a real vector.
!
! Adds `ENTRY` after the last entry of `A`.
!
! @note
! `A` can be unallocated on entry.
! It then becomes a vector of size 1.
! @endnote
!
! Examples
!
! - [test 6](|base|AppendUtility/examples/Append_test_6.F90)
!
! See also: [[Append_1a]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_1b(A, ENTRY)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, ENTRY]`
    REAL(DFP), INTENT(IN) :: ENTRY
    !! value added at the end of `A`
  END SUBROUTINE Append_1b
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join an integer vector and an integer scalar into one vector.
!
! Sets `C` to the entries of `A` followed by the scalar `B`.
! The old content and bounds of `C` are discarded.
! `A` can be empty.
!
! @note
! `C` can be unallocated on entry.
! @endnote
!
! Examples
!
! - [test 3](|base|AppendUtility/examples/Append_test_3.F90)
! - [test 7](|base|AppendUtility/examples/Append_test_7.F90)
! - [test 10](|base|AppendUtility/examples/Append_test_10.F90)
!   lower bound of the result is not 1 on entry
!
! See also: [[Append_1d]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_1c(C, A, B)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, B]`
    INTEGER(I4B), INTENT(IN) :: A(:)
    !! vector placed first
    INTEGER(I4B), INTENT(IN) :: B
    !! scalar placed last
  END SUBROUTINE Append_1c
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join a real vector and a real scalar into one real vector.
!
! Sets `C` to the entries of `A` followed by the scalar `B`.
! The old content and bounds of `C` are discarded.
! `A` can be empty.
!
! @note
! `C` can be unallocated on entry.
! @endnote
!
! Examples
!
! - [test 7](|base|AppendUtility/examples/Append_test_7.F90)
! - [test 10](|base|AppendUtility/examples/Append_test_10.F90)
!   lower bound of the result is not 1 on entry
!
! See also: [[Append_1c]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_1d(C, A, B)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, B]`
    REAL(DFP), INTENT(IN) :: A(:)
    !! vector placed first
    REAL(DFP), INTENT(IN) :: B
    !! scalar placed last
  END SUBROUTINE Append_1d
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Append an integer vector to the end of an integer vector.
!
! Adds the entries of `ENTRY` after the last entry of `A`.
! If `ENTRY` is empty, `A` does not change.
!
! @note
! `A` can be unallocated on entry.
! If `ENTRY` is empty too, `A` becomes an allocated vector of size 0.
! @endnote
!
! Examples
!
! - [test 1](|base|AppendUtility/examples/Append_test_1.F90)
! - [test 6](|base|AppendUtility/examples/Append_test_6.F90)
!
! See also: [[Append_2b]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_2a(A, ENTRY)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, ENTRY]`
    INTEGER(I4B), INTENT(IN) :: ENTRY(:)
    !! entries added at the end of `A`
  END SUBROUTINE Append_2a
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Append a real vector to the end of a real vector.
!
! Adds the entries of `ENTRY` after the last entry of `A`.
! If `ENTRY` is empty, `A` does not change.
!
! @note
! `A` can be unallocated on entry.
! If `ENTRY` is empty too, `A` becomes an allocated vector of size 0.
! @endnote
!
! Examples
!
! - [test 6](|base|AppendUtility/examples/Append_test_6.F90)
!
! See also: [[Append_2a]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_2b(A, ENTRY)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, ENTRY]`
    REAL(DFP), INTENT(IN) :: ENTRY(:)
    !! entries added at the end of `A`
  END SUBROUTINE Append_2b
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join two integer vectors into one integer vector.
!
! Sets `C` to the entries of `A` followed by the entries of `B`.
! The old content and bounds of `C` are discarded.
! `A` and `B` can be empty.
!
! @note
! `C` can be unallocated on entry.
! @endnote
!
! Examples
!
! - [test 3](|base|AppendUtility/examples/Append_test_3.F90)
! - [test 7](|base|AppendUtility/examples/Append_test_7.F90)
! - [test 10](|base|AppendUtility/examples/Append_test_10.F90)
!   lower bound of the result is not 1 on entry
!
! See also: [[Append_2d]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_2c(C, A, B)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, B]`
    INTEGER(I4B), INTENT(IN) :: A(:)
    !! first vector
    INTEGER(I4B), INTENT(IN) :: B(:)
    !! second vector
  END SUBROUTINE Append_2c
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join two real vectors into one real vector.
!
! Sets `C` to the entries of `A` followed by the entries of `B`.
! The old content and bounds of `C` are discarded.
! `A` and `B` can be empty.
!
! @note
! `C` can be unallocated on entry.
! @endnote
!
! Examples
!
! - [test 7](|base|AppendUtility/examples/Append_test_7.F90)
! - [test 10](|base|AppendUtility/examples/Append_test_10.F90)
!   lower bound of the result is not 1 on entry
!
! See also: [[Append_2c]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_2d(C, A, B)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, B]`
    REAL(DFP), INTENT(IN) :: A(:)
    !! first vector
    REAL(DFP), INTENT(IN) :: B(:)
    !! second vector
  END SUBROUTINE Append_2d
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join three integer vectors into one integer vector.
!
! Sets `D` to the entries of `A`, then `B`, then `C`.
! The old content and bounds of `D` are discarded.
! Any of the three vectors can be empty.
!
! @note
! `D` can be unallocated on entry.
! @endnote
!
! Changes:
!   - 2026-12-12: the argument order is `(D, A, B, C)`, before it was
!     `(D, C, A, B)`
!
! Examples
!
! - [test 7](|base|AppendUtility/examples/Append_test_7.F90)
! - [test 10](|base|AppendUtility/examples/Append_test_10.F90)
!   lower bound of the result is not 1 on entry
! - [test 11](|base|AppendUtility/examples/Append_test_11.F90)
!   positional arguments
!
! See also: [[Append_2f]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_2e(D, A, B, C)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: D(:)
    !! on return, `D = [A, B, C]`
    INTEGER(I4B), INTENT(IN) :: A(:)
    !! first vector
    INTEGER(I4B), INTENT(IN) :: B(:)
    !! second vector
    INTEGER(I4B), INTENT(IN) :: C(:)
    !! third vector
  END SUBROUTINE Append_2e
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join three real vectors into one real vector.
!
! Sets `D` to the entries of `A`, then `B`, then `C`.
! The old content and bounds of `D` are discarded.
! Any of the three vectors can be empty.
!
! @note
! `D` can be unallocated on entry.
! @endnote
!
! Changes:
!   - 2026-12-12: the argument order is `(D, A, B, C)`, before it was
!     `(D, C, A, B)`
!
! Examples
!
! - [test 7](|base|AppendUtility/examples/Append_test_7.F90)
! - [test 10](|base|AppendUtility/examples/Append_test_10.F90)
!   lower bound of the result is not 1 on entry
! - [test 11](|base|AppendUtility/examples/Append_test_11.F90)
!   positional arguments
!
! See also: [[Append_2e]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_2f(D, A, B, C)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: D(:)
    !! on return, `D = [A, B, C]`
    REAL(DFP), INTENT(IN) :: A(:)
    !! first vector
    REAL(DFP), INTENT(IN) :: B(:)
    !! second vector
    REAL(DFP), INTENT(IN) :: C(:)
    !! third vector
  END SUBROUTINE Append_2f
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Append an integer scalar to an integer vector if the mask is
!   true.
!
! Adds `ENTRY` after the last entry of `A`.
! This happens only if `mask` is true.
! Otherwise `A` does not change.
!
! @note
! `A` can be unallocated on entry.
! If `mask` is false, `A` then becomes an allocated vector of size 0.
! @endnote
!
! Examples
!
! - [test 4](|base|AppendUtility/examples/Append_test_4.F90)
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
!
! See also: [[Append_3b]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_3a(A, ENTRY, mask)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, ENTRY]` if `mask` is true
    INTEGER(I4B), INTENT(IN) :: ENTRY
    !! value added at the end of `A`
    LOGICAL(LGT), INTENT(IN) :: mask
    !! if true, `ENTRY` is added
  END SUBROUTINE Append_3a
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Append a real scalar to a real vector if the mask is true.
!
! Adds `ENTRY` after the last entry of `A`.
! This happens only if `mask` is true.
! Otherwise `A` does not change.
!
! @note
! `A` can be unallocated on entry.
! If `mask` is false, `A` then becomes an allocated vector of size 0.
! @endnote
!
! Examples
!
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
!
! See also: [[Append_3a]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_3b(A, ENTRY, mask)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, ENTRY]` if `mask` is true
    REAL(DFP), INTENT(IN) :: ENTRY
    !! value added at the end of `A`
    LOGICAL(LGT), INTENT(IN) :: mask
    !! if true, `ENTRY` is added
  END SUBROUTINE Append_3b
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join an integer vector and an integer scalar if the mask is
!   true.
!
! Sets `C` to the entries of `A` followed by the scalar `B`.
! This happens only if `mask` is true.
! Otherwise `C` is a copy of `A`.
! The old content and bounds of `C` are discarded.
!
! @note
! `C` can be unallocated on entry.
! `A` can be empty.
! @endnote
!
! Examples
!
! - [test 5](|base|AppendUtility/examples/Append_test_5.F90)
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
!
! See also: [[Append_3d]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_3c(C, A, B, mask)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, B]` if `mask` is true, else `C = A`
    INTEGER(I4B), INTENT(IN) :: A(:)
    !! vector, copied in full
    INTEGER(I4B), INTENT(IN) :: B
    !! scalar added after the entries of `A`
    LOGICAL(LGT), INTENT(IN) :: mask
    !! if true, `B` is added
  END SUBROUTINE Append_3c
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Join a real vector and a real scalar if the mask is true.
!
! Sets `C` to the entries of `A` followed by the scalar `B`.
! This happens only if `mask` is true.
! Otherwise `C` is a copy of `A`.
! The old content and bounds of `C` are discarded.
!
! @note
! `C` can be unallocated on entry.
! `A` can be empty.
! @endnote
!
! Examples
!
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
!
! See also: [[Append_3c]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_3d(C, A, B, mask)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, B]` if `mask` is true, else `C = A`
    REAL(DFP), INTENT(IN) :: A(:)
    !! vector, copied in full
    REAL(DFP), INTENT(IN) :: B
    !! scalar added after the entries of `A`
    LOGICAL(LGT), INTENT(IN) :: mask
    !! if true, `B` is added
  END SUBROUTINE Append_3d
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-10-16
! summary: Append the masked entries of an integer vector to an integer
!   vector.
!
! Adds the entries `ENTRY(i)` for which `mask(i)` is true after the last
! entry of `A`.
! If no entry is selected, `A` does not change.
!
! @note
! `A` can be unallocated on entry.
! If no entry is selected, `A` then becomes an allocated vector of
! size 0.
! @endnote
!
! @warning
! `mask` must have the same size as `ENTRY`, unless `ENTRY` is empty.
! Otherwise the routine stops the program with `ERROR STOP`.
! @endwarning
!
! Changes:
!   - 2026-12-12: the routine checks the size of `mask`
!
! Examples
!
! - [test 4](|base|AppendUtility/examples/Append_test_4.F90)
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
! - [test 12](|base|AppendUtility/examples/Append_test_12.F90)
!   wrong size of `mask`
!
! See also: [[Append_4b]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_4a(A, ENTRY, mask)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, PACK(ENTRY, mask)]`
    INTEGER(I4B), INTENT(IN) :: ENTRY(:)
    !! candidate entries
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! `mask(i)` selects `ENTRY(i)`, `SIZE(mask) = SIZE(ENTRY)`
  END SUBROUTINE Append_4a
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-10-16
! summary: Append the masked entries of a real vector to a real vector.
!
! Adds the entries `ENTRY(i)` for which `mask(i)` is true after the last
! entry of `A`.
! If no entry is selected, `A` does not change.
!
! @note
! `A` can be unallocated on entry.
! If no entry is selected, `A` then becomes an allocated vector of
! size 0.
! @endnote
!
! @warning
! `mask` must have the same size as `ENTRY`, unless `ENTRY` is empty.
! Otherwise the routine stops the program with `ERROR STOP`.
! @endwarning
!
! Changes:
!   - 2026-12-12: the routine checks the size of `mask`
!
! Examples
!
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
! - [test 12](|base|AppendUtility/examples/Append_test_12.F90)
!   wrong size of `mask`
!
! See also: [[Append_4a]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_4b(A, ENTRY, mask)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: A(:)
    !! on return, `A = [A, PACK(ENTRY, mask)]`
    REAL(DFP), INTENT(IN) :: ENTRY(:)
    !! candidate entries
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! `mask(i)` selects `ENTRY(i)`, `SIZE(mask) = SIZE(ENTRY)`
  END SUBROUTINE Append_4b
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                            Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-10-16
! summary: Join two integer vectors, keeping only the masked entries of
!   the second one.
!
! Sets `C` to all entries of `A`, followed by the entries `B(i)` for
! which `mask(i)` is true.
! The old content and bounds of `C` are discarded.
!
! If `A` is empty, `C` holds only the selected entries of `B`.
! If `B` is empty or no entry is selected, `C` is a copy of `A`.
!
! @note
! `C` can be unallocated on entry.
! @endnote
!
! @warning
! `mask` must have the same size as `B`, unless `B` is empty.
! Otherwise the routine stops the program with `ERROR STOP`.
! @endwarning
!
! Changes:
!   - 2026-12-12: the routine checks the size of `mask`
!
! Examples
!
! - [test 5](|base|AppendUtility/examples/Append_test_5.F90)
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
! - [test 12](|base|AppendUtility/examples/Append_test_12.F90)
!   wrong size of `mask`
!
! See also: [[Append_4d]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_4c(C, A, B, mask)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, PACK(B, mask)]`
    INTEGER(I4B), INTENT(IN) :: A(:)
    !! first vector, copied in full
    INTEGER(I4B), INTENT(IN) :: B(:)
    !! second vector, only the selected entries are copied
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! `mask(i)` selects `B(i)`, `SIZE(mask) = SIZE(B)`
  END SUBROUTINE Append_4c
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-10-16
! summary: Join two real vectors, keeping only the masked entries of
!   the second one.
!
! Sets `C` to all entries of `A`, followed by the entries `B(i)` for
! which `mask(i)` is true.
! The old content and bounds of `C` are discarded.
!
! If `A` is empty, `C` holds only the selected entries of `B`.
! If `B` is empty or no entry is selected, `C` is a copy of `A`.
!
! @note
! `C` can be unallocated on entry.
! @endnote
!
! @warning
! `mask` must have the same size as `B`, unless `B` is empty.
! Otherwise the routine stops the program with `ERROR STOP`.
! @endwarning
!
! Changes:
!   - 2026-12-12: the routine checks the size of `mask`
!
! Examples
!
! - [test 8](|base|AppendUtility/examples/Append_test_8.F90)
! - [test 12](|base|AppendUtility/examples/Append_test_12.F90)
!   wrong size of `mask`
!
! See also: [[Append_4c]]

INTERFACE Append
  MODULE PURE SUBROUTINE Append_4d(C, A, B, mask)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: C(:)
    !! on return, `C = [A, PACK(B, mask)]`
    REAL(DFP), INTENT(IN) :: A(:)
    !! first vector, copied in full
    REAL(DFP), INTENT(IN) :: B(:)
    !! second vector, only the selected entries are copied
    LOGICAL(LGT), INTENT(IN) :: mask(:)
    !! `mask(i)` selects `B(i)`, `SIZE(mask) = SIZE(B)`
  END SUBROUTINE Append_4d
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Operator `.APPEND.` that adds an integer scalar to an integer
!   vector.
!
! Returns a new vector with `ENTRY` placed after the last entry of `A`.
! The input vector `A` is not changed.
!
! Returns:
!   ans : INTEGER(I4B) vector - `[A, ENTRY]`, of size `SIZE(A) + 1`
!
! Examples
!
! - [test 2](|base|AppendUtility/examples/Append_test_2.F90)
! - [test 9](|base|AppendUtility/examples/Append_test_9.F90)
!
! See also: [[func_Append_1b]], [[func_Append_2a]]

INTERFACE OPERATOR(.APPEND.)
  MODULE PURE FUNCTION func_Append_1a(A, ENTRY) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: A(:)
    !! vector to extend
    INTEGER(I4B), INTENT(IN) :: ENTRY
    !! value placed after the last entry of `A`
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! the vector `[A, ENTRY]`
  END FUNCTION func_Append_1a
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Operator `.APPEND.` that adds a real scalar to a real vector.
!
! Returns a new vector with `ENTRY` placed after the last entry of `A`.
! The input vector `A` is not changed.
!
! Returns:
!   ans : REAL(DFP) vector - `[A, ENTRY]`, of size `SIZE(A) + 1`
!
! Examples
!
! - [test 9](|base|AppendUtility/examples/Append_test_9.F90)
!
! See also: [[func_Append_1a]], [[func_Append_2b]]

INTERFACE OPERATOR(.APPEND.)
  MODULE PURE FUNCTION func_Append_1b(A, ENTRY) RESULT(ans)
    REAL(DFP), INTENT(IN) :: A(:)
    !! vector to extend
    REAL(DFP), INTENT(IN) :: ENTRY
    !! value placed after the last entry of `A`
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! the vector `[A, ENTRY]`
  END FUNCTION func_Append_1b
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-16
! summary: Operator `.APPEND.` that joins two integer vectors into one.
!
! Returns a new vector that holds `A` followed by `ENTRY`.
! The input vectors are not changed.
!
! Returns:
!   ans : INTEGER(I4B) vector - `[A, ENTRY]`, of size
!   `SIZE(A) + SIZE(ENTRY)`
!
! Examples
!
! - [test 2](|base|AppendUtility/examples/Append_test_2.F90)
! - [test 9](|base|AppendUtility/examples/Append_test_9.F90)
!
! See also: [[func_Append_2b]], [[func_Append_1a]]

INTERFACE OPERATOR(.APPEND.)
  MODULE PURE FUNCTION func_Append_2a(A, ENTRY) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: A(:)
    !! first vector
    INTEGER(I4B), INTENT(IN) :: ENTRY(:)
    !! vector placed after `A`
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! the vector `[A, ENTRY]`
  END FUNCTION func_Append_2a
END INTERFACE OPERATOR(.APPEND.)

!----------------------------------------------------------------------------
!                                                             Append@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Operator `.APPEND.` that joins two real vectors into one.
!
! Returns a new vector that holds `A` followed by `ENTRY`.
! The input vectors are not changed.
!
! Returns:
!   ans : REAL(DFP) vector - `[A, ENTRY]`, of size
!   `SIZE(A) + SIZE(ENTRY)`
!
! Examples
!
! - [test 9](|base|AppendUtility/examples/Append_test_9.F90)
!
! See also: [[func_Append_2a]], [[func_Append_1b]]

INTERFACE OPERATOR(.APPEND.)
  MODULE PURE FUNCTION func_Append_2b(A, ENTRY) RESULT(ans)
    REAL(DFP), INTENT(IN) :: A(:)
    !! first vector
    REAL(DFP), INTENT(IN) :: ENTRY(:)
    !! vector placed after `A`
    REAL(DFP), ALLOCATABLE :: ans(:)
    !! the vector `[A, ENTRY]`
  END FUNCTION func_Append_2b
END INTERFACE

!----------------------------------------------------------------------------
!                                                          ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Join two `REAL32` vectors into a matrix with two columns.
!
! Returns a matrix whose first column is `a` and second column is `b`.
!
! If the vectors differ in length, the shorter column is padded with
! zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` rows.
!
! Returns:
!   ans : REAL(REAL32) matrix - shape `[MAX(SIZE(a), SIZE(b)), 2]`
!
! See also: [[colConcat_1b]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_1a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:)
    !! vector stored in column 1
    REAL(REAL32), INTENT(IN) :: b(:)
    !! vector stored in column 2
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! matrix with two columns, `ans(1:SIZE(a), 1) = a`
    !! and `ans(1:SIZE(b), 2) = b`
  END FUNCTION colConcat_1a
END INTERFACE ColConcat

!----------------------------------------------------------------------------
!                                                          ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Join two `REAL64` vectors into a matrix with two columns.
!
! Returns a matrix whose first column is `a` and second column is `b`.
!
! If the vectors differ in length, the shorter column is padded with
! zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` rows.
!
! Returns:
!   ans : REAL(REAL64) matrix - shape `[MAX(SIZE(a), SIZE(b)), 2]`
!
! Examples
!
! - [test 4](|base|AppendUtility/examples/ColConcat_test_4.F90)
!
! See also: [[colConcat_1a]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_1b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:)
    !! vector stored in column 1
    REAL(REAL64), INTENT(IN) :: b(:)
    !! vector stored in column 2
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! matrix with two columns, `ans(1:SIZE(a), 1) = a`
    !! and `ans(1:SIZE(b), 2) = b`
  END FUNCTION colConcat_1b
END INTERFACE ColConcat

!----------------------------------------------------------------------------
!                                                          ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Join two `INT64` vectors into a matrix with two columns.
!
! Returns a matrix whose first column is `a` and second column is `b`.
!
! If the vectors differ in length, the shorter column is padded with
! zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` rows.
!
! Returns:
!   ans : INTEGER(INT64) matrix - shape `[MAX(SIZE(a), SIZE(b)), 2]`
!
! See also: [[colConcat_1d]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_1c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:)
    !! vector stored in column 1
    INTEGER(INT64), INTENT(IN) :: b(:)
    !! vector stored in column 2
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! matrix with two columns, `ans(1:SIZE(a), 1) = a`
    !! and `ans(1:SIZE(b), 2) = b`
  END FUNCTION colConcat_1c
END INTERFACE ColConcat

!----------------------------------------------------------------------------
!                                                          ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Join two `INT32` vectors into a matrix with two columns.
!
! Returns a matrix whose first column is `a` and second column is `b`.
!
! If the vectors differ in length, the shorter column is padded with
! zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` rows.
!
! Returns:
!   ans : INTEGER(INT32) matrix - shape `[MAX(SIZE(a), SIZE(b)), 2]`
!
! Examples
!
! - [test 1](|base|AppendUtility/examples/ColConcat_test_1.F90)
! - [test 5](|base|AppendUtility/examples/ColConcat_test_5.F90)
!
! See also: [[colConcat_1c]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_1d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:)
    !! vector stored in column 1
    INTEGER(INT32), INTENT(IN) :: b(:)
    !! vector stored in column 2
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! matrix with two columns, `ans(1:SIZE(a), 1) = a`
    !! and `ans(1:SIZE(b), 2) = b`
  END FUNCTION colConcat_1d
END INTERFACE ColConcat

!----------------------------------------------------------------------------
!                                                          ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Join two `INT16` vectors into a matrix with two columns.
!
! Returns a matrix whose first column is `a` and second column is `b`.
!
! If the vectors differ in length, the shorter column is padded with
! zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` rows.
!
! Returns:
!   ans : INTEGER(INT16) matrix - shape `[MAX(SIZE(a), SIZE(b)), 2]`
!
! See also: [[colConcat_1f]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_1e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:)
    !! vector stored in column 1
    INTEGER(INT16), INTENT(IN) :: b(:)
    !! vector stored in column 2
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! matrix with two columns, `ans(1:SIZE(a), 1) = a`
    !! and `ans(1:SIZE(b), 2) = b`
  END FUNCTION colConcat_1e
END INTERFACE ColConcat

!----------------------------------------------------------------------------
!                                                          ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Join two `INT8` vectors into a matrix with two columns.
!
! Returns a matrix whose first column is `a` and second column is `b`.
!
! If the vectors differ in length, the shorter column is padded with
! zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` rows.
!
! Returns:
!   ans : INTEGER(INT8) matrix - shape `[MAX(SIZE(a), SIZE(b)), 2]`
!
! See also: [[colConcat_1e]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_1f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:)
    !! vector stored in column 1
    INTEGER(INT8), INTENT(IN) :: b(:)
    !! vector stored in column 2
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! matrix with two columns, `ans(1:SIZE(a), 1) = a`
    !! and `ans(1:SIZE(b), 2) = b`
  END FUNCTION colConcat_1f
END INTERFACE ColConcat

!----------------------------------------------------------------------------
!                                                          ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Operator `.ColConcat.` that joins two vectors into a matrix.
!
! `a .ColConcat. b` returns a matrix whose first column is `a` and
! second column is `b`.
! It works for `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`
! vectors.
! Both vectors must have the same type and kind.
!
! If the vectors differ in length, the shorter column is padded with
! zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` rows.
!
! Returns:
!   ans : matrix of the vector type - shape
!   `[MAX(SIZE(a), SIZE(b)), 2]`
!
! Examples
!
! - [test 5](|base|AppendUtility/examples/ColConcat_test_5.F90)
!
! See also: [[ColConcat]]

INTERFACE OPERATOR(.ColConcat.)
  MODULE PROCEDURE colConcat_1a, colConcat_1b, colConcat_1c, &
    colConcat_1d, colConcat_1e, colConcat_1f
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Add a vector as the last column of a matrix.
!
! Returns a new matrix.
! Its first columns are the columns of the matrix `a`.
! Its last column is the vector `b`.
! This covers `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`.
! Both arguments must have the same type and kind.
!
! If `SIZE(b)` differs from the number of rows of `a`, the shorter part
! is padded with zeros.
! The result has `MAX(SIZE(a, 1), SIZE(b))` rows and `SIZE(a, 2) + 1`
! columns.
!
! The same procedures are available as the operator `.ColConcat.`.
!
! Returns:
!   ans : matrix of the same type as `a` - shape
!   `[MAX(SIZE(a, 1), SIZE(b)), SIZE(a, 2) + 1]`
!
! Examples
!
! - [test 2](|base|AppendUtility/examples/ColConcat_test_2.F90)
! - [test 4](|base|AppendUtility/examples/ColConcat_test_4.F90)
! - [test 5](|base|AppendUtility/examples/ColConcat_test_5.F90)
!   with the operator
!
! See also: [[colConcat_3a]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_2a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    REAL(REAL32), INTENT(IN) :: b(:)
    !! vector, copied to the last column
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_2a

  MODULE PURE FUNCTION colConcat_2b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    REAL(REAL64), INTENT(IN) :: b(:)
    !! vector, copied to the last column
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_2b

  MODULE PURE FUNCTION colConcat_2c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT64), INTENT(IN) :: b(:)
    !! vector, copied to the last column
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_2c

  MODULE PURE FUNCTION colConcat_2d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT32), INTENT(IN) :: b(:)
    !! vector, copied to the last column
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_2d

  MODULE PURE FUNCTION colConcat_2e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT16), INTENT(IN) :: b(:)
    !! vector, copied to the last column
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_2e

  MODULE PURE FUNCTION colConcat_2f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT8), INTENT(IN) :: b(:)
    !! vector, copied to the last column
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_2f
END INTERFACE ColConcat

INTERFACE OPERATOR(.ColConcat.)
  MODULE PROCEDURE colConcat_2a, colConcat_2b, colConcat_2c, &
    colConcat_2d, colConcat_2e, colConcat_2f
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Add a vector as the first column of a matrix.
!
! Returns a new matrix.
! Its first column is the vector `a`.
! Its other columns are the columns of the matrix `b`.
! This covers `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`.
! Both arguments must have the same type and kind.
!
! If `SIZE(a)` differs from the number of rows of `b`, the shorter part
! is padded with zeros.
! The result has `MAX(SIZE(a), SIZE(b, 1))` rows and `SIZE(b, 2) + 1`
! columns.
!
! The same procedures are available as the operator `.ColConcat.`.
!
! Returns:
!   ans : matrix of the same type as `b` - shape
!   `[MAX(SIZE(a), SIZE(b, 1)), SIZE(b, 2) + 1]`
!
! Examples
!
! - [test 2](|base|AppendUtility/examples/ColConcat_test_2.F90)
! - [test 4](|base|AppendUtility/examples/ColConcat_test_4.F90)
! - [test 5](|base|AppendUtility/examples/ColConcat_test_5.F90)
!   with the operator
!
! See also: [[colConcat_2a]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_3a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:)
    !! vector, copied to the first column
    REAL(REAL32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_3a

  MODULE PURE FUNCTION colConcat_3b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:)
    !! vector, copied to the first column
    REAL(REAL64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_3b

  MODULE PURE FUNCTION colConcat_3c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:)
    !! vector, copied to the first column
    INTEGER(INT64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_3c

  MODULE PURE FUNCTION colConcat_3d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:)
    !! vector, copied to the first column
    INTEGER(INT32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_3d

  MODULE PURE FUNCTION colConcat_3e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:)
    !! vector, copied to the first column
    INTEGER(INT16), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_3e

  MODULE PURE FUNCTION colConcat_3f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:)
    !! vector, copied to the first column
    INTEGER(INT8), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_3f
END INTERFACE ColConcat

INTERFACE OPERATOR(.ColConcat.)
  MODULE PROCEDURE colConcat_3a, colConcat_3b, colConcat_3c, &
    & colConcat_3d, colConcat_3e, colConcat_3f
END INTERFACE

!----------------------------------------------------------------------------
!                                                    ColConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Place two matrices side by side in one matrix.
!
! Returns a new matrix.
! Its first columns are the columns of `a`.
! Its last columns are the columns of `b`.
! This covers `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`.
! Both arguments must have the same type and kind.
!
! If the matrices have different numbers of rows, the shorter one is
! padded with zeros.
! The result has `MAX(SIZE(a, 1), SIZE(b, 1))` rows and
! `SIZE(a, 2) + SIZE(b, 2)` columns.
!
! The same procedures are available as the operator `.ColConcat.`.
!
! Returns:
!   ans : matrix of the same type as `a` - shape
!   `[MAX(SIZE(a, 1), SIZE(b, 1)), SIZE(a, 2) + SIZE(b, 2)]`
!
! Examples
!
! - [test 3](|base|AppendUtility/examples/ColConcat_test_3.F90)
! - [test 4](|base|AppendUtility/examples/ColConcat_test_4.F90)
! - [test 5](|base|AppendUtility/examples/ColConcat_test_5.F90)
!   with the operator
!
! See also: [[colConcat_2a]]

INTERFACE ColConcat
  MODULE PURE FUNCTION colConcat_4a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    REAL(REAL32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_4a

  MODULE PURE FUNCTION colConcat_4b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    REAL(REAL64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_4b

  MODULE PURE FUNCTION colConcat_4c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_4c

  MODULE PURE FUNCTION colConcat_4d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_4d

  MODULE PURE FUNCTION colConcat_4e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT16), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_4e

  MODULE PURE FUNCTION colConcat_4f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 2)` columns
    INTEGER(INT8), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 2)` columns
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION colConcat_4f
END INTERFACE ColConcat

INTERFACE OPERATOR(.ColConcat.)
  MODULE PROCEDURE colConcat_4a, colConcat_4b, colConcat_4c, &
    colConcat_4d, colConcat_4e, colConcat_4f
END INTERFACE

!----------------------------------------------------------------------------
!                                                    RowConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Join two vectors into a matrix with two rows.
!
! Returns a matrix whose first row is `a` and second row is `b`.
! This covers `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`.
! Both vectors must have the same type and kind.
!
! If the vectors differ in length, the shorter row is padded with zeros.
! The matrix has `MAX(SIZE(a), SIZE(b))` columns.
!
! The same procedures are available as the operator `.RowConcat.`.
!
! Returns:
!   ans : matrix of the vector type - shape
!   `[2, MAX(SIZE(a), SIZE(b))]`
!
! Examples
!
! - [test 1](|base|AppendUtility/examples/RowConcat_test_1.F90)
! - [test 4](|base|AppendUtility/examples/RowConcat_test_4.F90)
! - [test 5](|base|AppendUtility/examples/RowConcat_test_5.F90)
!   with the operator
!
! See also: [[rowConcat_2a]]

INTERFACE RowConcat
  MODULE PURE FUNCTION rowConcat_1a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:)
    !! vector stored in row 1
    REAL(REAL32), INTENT(IN) :: b(:)
    !! vector stored in row 2
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! matrix with two rows, `ans(1, 1:SIZE(a)) = a`
    !! and `ans(2, 1:SIZE(b)) = b`
  END FUNCTION rowConcat_1a

  MODULE PURE FUNCTION rowConcat_1b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:)
    !! vector stored in row 1
    REAL(REAL64), INTENT(IN) :: b(:)
    !! vector stored in row 2
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! matrix with two rows, `ans(1, 1:SIZE(a)) = a`
    !! and `ans(2, 1:SIZE(b)) = b`
  END FUNCTION rowConcat_1b

  MODULE PURE FUNCTION rowConcat_1c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:)
    !! vector stored in row 1
    INTEGER(INT64), INTENT(IN) :: b(:)
    !! vector stored in row 2
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! matrix with two rows, `ans(1, 1:SIZE(a)) = a`
    !! and `ans(2, 1:SIZE(b)) = b`
  END FUNCTION rowConcat_1c

  MODULE PURE FUNCTION rowConcat_1d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:)
    !! vector stored in row 1
    INTEGER(INT32), INTENT(IN) :: b(:)
    !! vector stored in row 2
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! matrix with two rows, `ans(1, 1:SIZE(a)) = a`
    !! and `ans(2, 1:SIZE(b)) = b`
  END FUNCTION rowConcat_1d

  MODULE PURE FUNCTION rowConcat_1e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:)
    !! vector stored in row 1
    INTEGER(INT16), INTENT(IN) :: b(:)
    !! vector stored in row 2
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! matrix with two rows, `ans(1, 1:SIZE(a)) = a`
    !! and `ans(2, 1:SIZE(b)) = b`
  END FUNCTION rowConcat_1e

  MODULE PURE FUNCTION rowConcat_1f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:)
    !! vector stored in row 1
    INTEGER(INT8), INTENT(IN) :: b(:)
    !! vector stored in row 2
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! matrix with two rows, `ans(1, 1:SIZE(a)) = a`
    !! and `ans(2, 1:SIZE(b)) = b`
  END FUNCTION rowConcat_1f
END INTERFACE RowConcat

INTERFACE OPERATOR(.rowConcat.)
  MODULE PROCEDURE rowConcat_1a, rowConcat_1b, rowConcat_1c, &
    rowConcat_1d, rowConcat_1e, rowConcat_1f
END INTERFACE

!----------------------------------------------------------------------------
!                                                    rowConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Add a vector as the last row of a matrix.
!
! Returns a new matrix.
! Its first rows are the rows of the matrix `a`.
! Its last row is the vector `b`.
! This covers `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`.
! Both arguments must have the same type and kind.
!
! If `SIZE(b)` differs from the number of columns of `a`, the shorter
! part is padded with zeros.
! The result has `SIZE(a, 1) + 1` rows and `MAX(SIZE(a, 2), SIZE(b))`
! columns.
!
! The same procedures are available as the operator `.RowConcat.`.
!
! Returns:
!   ans : matrix of the same type as `a` - shape
!   `[SIZE(a, 1) + 1, MAX(SIZE(a, 2), SIZE(b))]`
!
! Examples
!
! - [test 2](|base|AppendUtility/examples/RowConcat_test_2.F90)
! - [test 4](|base|AppendUtility/examples/RowConcat_test_4.F90)
! - [test 5](|base|AppendUtility/examples/RowConcat_test_5.F90)
!   with the operator
!
! See also: [[rowConcat_3a]]

INTERFACE RowConcat
  MODULE PURE FUNCTION rowConcat_2a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    REAL(REAL32), INTENT(IN) :: b(:)
    !! vector, copied to the last row
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_2a

  MODULE PURE FUNCTION rowConcat_2b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    REAL(REAL64), INTENT(IN) :: b(:)
    !! vector, copied to the last row
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_2b

  MODULE PURE FUNCTION rowConcat_2c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT64), INTENT(IN) :: b(:)
    !! vector, copied to the last row
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_2c

  MODULE PURE FUNCTION rowConcat_2d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT32), INTENT(IN) :: b(:)
    !! vector, copied to the last row
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_2d

  MODULE PURE FUNCTION rowConcat_2e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT16), INTENT(IN) :: b(:)
    !! vector, copied to the last row
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_2e

  MODULE PURE FUNCTION rowConcat_2f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT8), INTENT(IN) :: b(:)
    !! vector, copied to the last row
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_2f
END INTERFACE RowConcat

INTERFACE OPERATOR(.rowConcat.)
  MODULE PROCEDURE rowConcat_2a, rowConcat_2b, rowConcat_2c, &
    rowConcat_2d, rowConcat_2e, rowConcat_2f
END INTERFACE

!----------------------------------------------------------------------------
!                                                    rowConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Add a vector as the first row of a matrix.
!
! Returns a new matrix.
! Its first row is the vector `a`.
! Its other rows are the rows of the matrix `b`.
! This covers `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`.
! Both arguments must have the same type and kind.
!
! If `SIZE(a)` differs from the number of columns of `b`, the shorter
! part is padded with zeros.
! The result has `SIZE(b, 1) + 1` rows and `MAX(SIZE(b, 2), SIZE(a))`
! columns.
!
! The same procedures are available as the operator `.RowConcat.`.
!
! Returns:
!   ans : matrix of the same type as `b` - shape
!   `[SIZE(b, 1) + 1, MAX(SIZE(b, 2), SIZE(a))]`
!
! Examples
!
! - [test 2](|base|AppendUtility/examples/RowConcat_test_2.F90)
! - [test 4](|base|AppendUtility/examples/RowConcat_test_4.F90)
! - [test 5](|base|AppendUtility/examples/RowConcat_test_5.F90)
!   with the operator
!
! See also: [[rowConcat_2a]]

INTERFACE RowConcat
  MODULE PURE FUNCTION rowConcat_3a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:)
    !! vector, copied to the first row
    REAL(REAL32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_3a

  MODULE PURE FUNCTION rowConcat_3b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:)
    !! vector, copied to the first row
    REAL(REAL64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_3b

  MODULE PURE FUNCTION rowConcat_3c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:)
    !! vector, copied to the first row
    INTEGER(INT64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_3c

  MODULE PURE FUNCTION rowConcat_3d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:)
    !! vector, copied to the first row
    INTEGER(INT32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_3d

  MODULE PURE FUNCTION rowConcat_3e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:)
    !! vector, copied to the first row
    INTEGER(INT16), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_3e

  MODULE PURE FUNCTION rowConcat_3f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:)
    !! vector, copied to the first row
    INTEGER(INT8), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_3f
END INTERFACE RowConcat

INTERFACE OPERATOR(.rowConcat.)
  MODULE PROCEDURE rowConcat_3a, rowConcat_3b, rowConcat_3c, &
    & rowConcat_3d, rowConcat_3e, rowConcat_3f
END INTERFACE

!----------------------------------------------------------------------------
!                                                          rowConcat@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-24
! summary: Stack two matrices on top of each other in one matrix.
!
! Returns a new matrix.
! Its first rows are the rows of `a`.
! Its last rows are the rows of `b`.
! This covers `REAL32`, `REAL64`, `INT64`, `INT32`, `INT16` and `INT8`.
! Both arguments must have the same type and kind.
!
! If the matrices have different numbers of columns, the narrower one is
! padded with zeros.
! The result has `SIZE(a, 1) + SIZE(b, 1)` rows and
! `MAX(SIZE(a, 2), SIZE(b, 2))` columns.
!
! The same procedures are available as the operator `.RowConcat.`.
!
! Returns:
!   ans : matrix of the same type as `a` - shape
!   `[SIZE(a, 1) + SIZE(b, 1), MAX(SIZE(a, 2), SIZE(b, 2))]`
!
! Examples
!
! - [test 3](|base|AppendUtility/examples/RowConcat_test_3.F90)
! - [test 4](|base|AppendUtility/examples/RowConcat_test_4.F90)
! - [test 5](|base|AppendUtility/examples/RowConcat_test_5.F90)
!   with the operator
!
! See also: [[rowConcat_2a]]

INTERFACE RowConcat
  MODULE PURE FUNCTION rowConcat_4a(a, b) RESULT(ans)
    REAL(REAL32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    REAL(REAL32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    REAL(REAL32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_4a

  MODULE PURE FUNCTION rowConcat_4b(a, b) RESULT(ans)
    REAL(REAL64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    REAL(REAL64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    REAL(REAL64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_4b

  MODULE PURE FUNCTION rowConcat_4c(a, b) RESULT(ans)
    INTEGER(INT64), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT64), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT64), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_4c

  MODULE PURE FUNCTION rowConcat_4d(a, b) RESULT(ans)
    INTEGER(INT32), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT32), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT32), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_4d

  MODULE PURE FUNCTION rowConcat_4e(a, b) RESULT(ans)
    INTEGER(INT16), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT16), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT16), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_4e

  MODULE PURE FUNCTION rowConcat_4f(a, b) RESULT(ans)
    INTEGER(INT8), INTENT(IN) :: a(:, :)
    !! matrix, copied to the first `SIZE(a, 1)` rows
    INTEGER(INT8), INTENT(IN) :: b(:, :)
    !! matrix, copied to the last `SIZE(b, 1)` rows
    INTEGER(INT8), ALLOCATABLE :: ans(:, :)
    !! joined matrix
  END FUNCTION rowConcat_4f
END INTERFACE RowConcat

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

INTERFACE OPERATOR(.rowConcat.)
  MODULE PROCEDURE rowConcat_4a, rowConcat_4b, rowConcat_4c, &
    rowConcat_4d, rowConcat_4e, rowConcat_4f
END INTERFACE

END MODULE AppendUtility
