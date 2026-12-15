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
! date: 2025-10-14
! summary: Reverses the entries of arrays in place.
!
! The module provides the generic subroutine `Reverse`. It changes only
! the given range or block of the array.
!
! The forms of the call are
!
!```fortran
! CALL Reverse(ans, n1, n2)
! CALL Reverse(ans, r1, r2, c1, c2, dim)
! CALL Reverse(ans, r1, r2, c1, c2, d1, d2, dim)
!```
!
! `Reverse` supports
!
! - integer and real vectors, `ans(n1:n2)`,
! - integer and real matrices, `ans(r1:r2, c1:c2)`,
! - integer and real rank-3 arrays, `ans(r1:r2, c1:c2, d1:d2)`.
!
! The integer kinds are `INT8`, `INT16`, `INT32` and `INT64`.
! The real kinds are `REAL32` and `REAL64`.

MODULE ReverseUtility
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: INT16
USE GlobalData, ONLY: INT32
USE GlobalData, ONLY: INT64
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
IMPLICIT NONE

PRIVATE

PUBLIC :: Reverse

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-14
! summary: Reverses a part of an integer vector in place.
!
! Reverses the order of the entries `ans(n1:n2)` in place.
! Entries outside `n1:n2` stay unchanged.
!
! This version works for `INT8`, `INT16`, `INT32` and `INT64`.
!
! If `n1 >= n2`, nothing changes.
!
! @note
! The routine does not check `n1` and `n2` against the bounds of `ans`.
! Keep `1 <= n1` and `n2 <= SIZE(ans)`.
! @endnote
!
! Formula:
!   $$\mathrm{ans}_{n_1+k} \leftarrow \mathrm{ans}_{n_2-k}, \quad
!     k = 0, \dots, n_2 - n_1$$
!
! Examples
!
! - [test 1](|base|ReverseUtility/examples/Reverse_test_1.F90)
! - [test 6](|base|ReverseUtility/examples/Reverse_test_6.F90)
!   imported from the module `Utility`

INTERFACE Reverse
  MODULE PURE SUBROUTINE Reverse_Int8_R1(ans, n1, n2)
    INTEGER(INT8), INTENT(INOUT) :: ans(:)
    !! vector, `ans(n1:n2)` holds the reversed range on return
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! first and last index of the range to reverse
  END SUBROUTINE Reverse_Int8_R1

  MODULE PURE SUBROUTINE Reverse_Int16_R1(ans, n1, n2)
    INTEGER(INT16), INTENT(INOUT) :: ans(:)
    !! vector, `ans(n1:n2)` holds the reversed range on return
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! first and last index of the range to reverse
  END SUBROUTINE Reverse_Int16_R1

  MODULE PURE SUBROUTINE Reverse_Int32_R1(ans, n1, n2)
    INTEGER(INT32), INTENT(INOUT) :: ans(:)
    !! vector, `ans(n1:n2)` holds the reversed range on return
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! first and last index of the range to reverse
  END SUBROUTINE Reverse_Int32_R1

  MODULE PURE SUBROUTINE Reverse_Int64_R1(ans, n1, n2)
    INTEGER(INT64), INTENT(INOUT) :: ans(:)
    !! vector, `ans(n1:n2)` holds the reversed range on return
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! first and last index of the range to reverse
  END SUBROUTINE Reverse_Int64_R1
END INTERFACE Reverse

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-14
! summary: Reverses a part of a real vector in place.
!
! Reverses the order of the entries `ans(n1:n2)` in place.
! Entries outside `n1:n2` stay unchanged.
!
! This version works for `REAL32` and `REAL64`.
!
! If `n1 >= n2`, nothing changes.
!
! @note
! The routine does not check `n1` and `n2` against the bounds of `ans`.
! Keep `1 <= n1` and `n2 <= SIZE(ans)`.
! @endnote
!
! Formula:
!   $$\mathrm{ans}_{n_1+k} \leftarrow \mathrm{ans}_{n_2-k}, \quad
!     k = 0, \dots, n_2 - n_1$$
!
! Examples
!
! - [test 2](|base|ReverseUtility/examples/Reverse_test_2.F90)

INTERFACE Reverse
  MODULE PURE SUBROUTINE Reverse_Real32_R1(ans, n1, n2)
    REAL(REAL32), INTENT(INOUT) :: ans(:)
    !! vector, `ans(n1:n2)` holds the reversed range on return
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! first and last index of the range to reverse
  END SUBROUTINE Reverse_Real32_R1

  MODULE PURE SUBROUTINE Reverse_Real64_R1(ans, n1, n2)
    REAL(REAL64), INTENT(INOUT) :: ans(:)
    !! vector, `ans(n1:n2)` holds the reversed range on return
    INTEGER(I4B), INTENT(IN) :: n1, n2
    !! first and last index of the range to reverse
  END SUBROUTINE Reverse_Real64_R1
END INTERFACE Reverse

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-14
! summary: Reverses a block of an integer matrix along a dimension.
!
! Reverses rows or columns in the block `ans(r1:r2, c1:c2)` in place.
! Entries outside the block stay unchanged.
!
! This version works for `INT8`, `INT16`, `INT32` and `INT64`.
!
! - `dim=1` reverses the rows `r1:r2` in each column `c1:c2`.
!   This flips the block upside down.
! - `dim=2` reverses the columns `c1:c2` in each row `r1:r2`.
!   This flips the block left to right.
!
! For any other `dim`, nothing changes.
!
! @note
! The routine does not check the bounds against the shape of `ans`.
! @endnote
!
! Formula:
!   $$\mathrm{dim}=1: \ \mathrm{ans}_{r_1+k,\,j} \leftarrow
!     \mathrm{ans}_{r_2-k,\,j}, \quad c_1 \le j \le c_2$$
!   $$\mathrm{dim}=2: \ \mathrm{ans}_{i,\,c_1+k} \leftarrow
!     \mathrm{ans}_{i,\,c_2-k}, \quad r_1 \le i \le r_2$$
!
! Examples
!
! - [test 3](|base|ReverseUtility/examples/Reverse_test_3.F90)

INTERFACE Reverse
  MODULE PURE SUBROUTINE Reverse_Int8_R2(ans, r1, r2, c1, c2, dim)
    INTEGER(INT8), INTENT(INOUT) :: ans(:, :)
    !! matrix, `ans(r1:r2, c1:c2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2
    !! row range `r1:r2` and column range `c1:c2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! `dim=1` reverses the rows, `dim=2` reverses the columns
  END SUBROUTINE Reverse_Int8_R2

  MODULE PURE SUBROUTINE Reverse_Int16_R2(ans, r1, r2, c1, c2, dim)
    INTEGER(INT16), INTENT(INOUT) :: ans(:, :)
    !! matrix, `ans(r1:r2, c1:c2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2
    !! row range `r1:r2` and column range `c1:c2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! `dim=1` reverses the rows, `dim=2` reverses the columns
  END SUBROUTINE Reverse_Int16_R2

  MODULE PURE SUBROUTINE Reverse_Int32_R2(ans, r1, r2, c1, c2, dim)
    INTEGER(INT32), INTENT(INOUT) :: ans(:, :)
    !! matrix, `ans(r1:r2, c1:c2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2
    !! row range `r1:r2` and column range `c1:c2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! `dim=1` reverses the rows, `dim=2` reverses the columns
  END SUBROUTINE Reverse_Int32_R2

  MODULE PURE SUBROUTINE Reverse_Int64_R2(ans, r1, r2, c1, c2, dim)
    INTEGER(INT64), INTENT(INOUT) :: ans(:, :)
    !! matrix, `ans(r1:r2, c1:c2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2
    !! row range `r1:r2` and column range `c1:c2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! `dim=1` reverses the rows, `dim=2` reverses the columns
  END SUBROUTINE Reverse_Int64_R2
END INTERFACE Reverse

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-14
! summary: Reverses a block of a real matrix along a dimension.
!
! Reverses rows or columns in the block `ans(r1:r2, c1:c2)` in place.
! Entries outside the block stay unchanged.
!
! This version works for `REAL32` and `REAL64`.
!
! - `dim=1` reverses the rows `r1:r2` in each column `c1:c2`.
!   This flips the block upside down.
! - `dim=2` reverses the columns `c1:c2` in each row `r1:r2`.
!   This flips the block left to right.
!
! For any other `dim`, nothing changes.
!
! @note
! The routine does not check the bounds against the shape of `ans`.
! @endnote
!
! Formula:
!   $$\mathrm{dim}=1: \ \mathrm{ans}_{r_1+k,\,j} \leftarrow
!     \mathrm{ans}_{r_2-k,\,j}, \quad c_1 \le j \le c_2$$
!   $$\mathrm{dim}=2: \ \mathrm{ans}_{i,\,c_1+k} \leftarrow
!     \mathrm{ans}_{i,\,c_2-k}, \quad r_1 \le i \le r_2$$
!
! Examples
!
! - [test 4](|base|ReverseUtility/examples/Reverse_test_4.F90)

INTERFACE Reverse
  MODULE PURE SUBROUTINE Reverse_Real32_R2(ans, r1, r2, c1, c2, dim)
    REAL(REAL32), INTENT(INOUT) :: ans(:, :)
    !! matrix, `ans(r1:r2, c1:c2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2
    !! row range `r1:r2` and column range `c1:c2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! `dim=1` reverses the rows, `dim=2` reverses the columns
  END SUBROUTINE Reverse_Real32_R2

  MODULE PURE SUBROUTINE Reverse_Real64_R2(ans, r1, r2, c1, c2, dim)
    REAL(REAL64), INTENT(INOUT) :: ans(:, :)
    !! matrix, `ans(r1:r2, c1:c2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2
    !! row range `r1:r2` and column range `c1:c2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! `dim=1` reverses the rows, `dim=2` reverses the columns
  END SUBROUTINE Reverse_Real64_R2
END INTERFACE Reverse

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-10-14
! summary: Reverses a block of a real rank-3 array along a dimension.
!
! Reverses the order of entries in the block `ans(r1:r2, c1:c2, d1:d2)`
! in place. Entries outside the block stay unchanged.
!
! This version works for `REAL32` and `REAL64`.
!
! - `dim=1` reverses the order along the first index `r1:r2`.
! - `dim=2` reverses the order along the second index `c1:c2`.
! - `dim=3` reverses the order along the third index `d1:d2`.
!
! For any other `dim`, nothing changes.
!
! @note
! The routine does not check the bounds against the shape of `ans`.
! @endnote
!
! Formula:
!   The formula is for `dim=3`. The other values of `dim` work the
!   same way.
!   $$\mathrm{ans}_{i,\,j,\,d_1+k} \leftarrow
!     \mathrm{ans}_{i,\,j,\,d_2-k}, \quad k = 0, \dots, d_2 - d_1$$
!
! Examples
!
! - [test 5](|base|ReverseUtility/examples/Reverse_test_5.F90)

INTERFACE Reverse
  MODULE PURE SUBROUTINE Reverse_Real64_R3(ans, r1, r2, c1, c2, d1, d2, &
                                           dim)
    REAL(REAL64), INTENT(INOUT) :: ans(:, :, :)
    !! array, `ans(r1:r2, c1:c2, d1:d2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2, d1, d2
    !! ranges `r1:r2`, `c1:c2` and `d1:d2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension to reverse, 1, 2 or 3
  END SUBROUTINE Reverse_Real64_R3

  MODULE PURE SUBROUTINE Reverse_Real32_R3(ans, r1, r2, c1, c2, d1, d2, &
                                           dim)
    REAL(REAL32), INTENT(INOUT) :: ans(:, :, :)
    !! array, `ans(r1:r2, c1:c2, d1:d2)` holds the reversed block on return
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2, d1, d2
    !! ranges `r1:r2`, `c1:c2` and `d1:d2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension to reverse, 1, 2 or 3
  END SUBROUTINE Reverse_Real32_R3
END INTERFACE Reverse

!----------------------------------------------------------------------------
!                                                                    Reverse
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Reverses a block of an integer rank-3 array along a dimension.
!
! Reverses the order of entries in the block `ans(r1:r2, c1:c2, d1:d2)`
! in place. Entries outside the block stay unchanged.
!
! This version works for `INT8`, `INT16`, `INT32` and `INT64`.
!
! - `dim=1` reverses the order along the first index `r1:r2`.
! - `dim=2` reverses the order along the second index `c1:c2`.
! - `dim=3` reverses the order along the third index `d1:d2`.
!
! For any other `dim`, nothing changes.
!
! @note
! The routine does not check the bounds against the shape of `ans`.
! @endnote
!
! Formula:
!   The formula is for `dim=3`. The other values of `dim` work the
!   same way.
!   $$\mathrm{ans}_{i,\,j,\,d_1+k} \leftarrow
!     \mathrm{ans}_{i,\,j,\,d_2-k}, \quad k = 0, \dots, d_2 - d_1$$
!
! Examples
!
! - [test 7](|base|ReverseUtility/examples/Reverse_test_7.F90)
!
! See also: [[Reverse_Real64_R3]]

INTERFACE Reverse
  MODULE PURE SUBROUTINE Reverse_Int8_R3(ans, r1, r2, c1, c2, d1, d2, &
                                         dim)
    INTEGER(INT8), INTENT(INOUT) :: ans(:, :, :)
    !! array, `ans(r1:r2, c1:c2, d1:d2)` holds the reversed block
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2, d1, d2
    !! ranges `r1:r2`, `c1:c2` and `d1:d2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension to reverse, 1, 2 or 3
  END SUBROUTINE Reverse_Int8_R3

  MODULE PURE SUBROUTINE Reverse_Int16_R3(ans, r1, r2, c1, c2, d1, d2, &
                                          dim)
    INTEGER(INT16), INTENT(INOUT) :: ans(:, :, :)
    !! array, `ans(r1:r2, c1:c2, d1:d2)` holds the reversed block
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2, d1, d2
    !! ranges `r1:r2`, `c1:c2` and `d1:d2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension to reverse, 1, 2 or 3
  END SUBROUTINE Reverse_Int16_R3

  MODULE PURE SUBROUTINE Reverse_Int32_R3(ans, r1, r2, c1, c2, d1, d2, &
                                          dim)
    INTEGER(INT32), INTENT(INOUT) :: ans(:, :, :)
    !! array, `ans(r1:r2, c1:c2, d1:d2)` holds the reversed block
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2, d1, d2
    !! ranges `r1:r2`, `c1:c2` and `d1:d2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension to reverse, 1, 2 or 3
  END SUBROUTINE Reverse_Int32_R3

  MODULE PURE SUBROUTINE Reverse_Int64_R3(ans, r1, r2, c1, c2, d1, d2, &
                                          dim)
    INTEGER(INT64), INTENT(INOUT) :: ans(:, :, :)
    !! array, `ans(r1:r2, c1:c2, d1:d2)` holds the reversed block
    INTEGER(I4B), INTENT(IN) :: r1, r2, c1, c2, d1, d2
    !! ranges `r1:r2`, `c1:c2` and `d1:d2` of the block
    INTEGER(I4B), INTENT(IN) :: dim
    !! dimension to reverse, 1, 2 or 3
  END SUBROUTINE Reverse_Int64_R3
END INTERFACE Reverse

END MODULE ReverseUtility
