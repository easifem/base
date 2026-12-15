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
! date: 2021-04-03
! summary: Contraction of arrays of rank up to four.
!
! This module contracts arrays of rank up to four.
! The generic function `Matmul` returns the result.
! The generic subroutine `Matmul_` writes it into an array of the
! caller.
!
! Both contract the last index of `a1` with the first index of `a2`.
! The rank of the result is `RANK(a1) + RANK(a2) - 2`.
! All arrays are `REAL(DFP)`.
!
! These rank combinations are available:
!
! - rank-4 `a1` with rank-1, 2, 3 or 4 `a2`,
! - rank-3 `a1` with rank-1, 2, 3 or 4 `a2`,
! - rank-2 `a1` with rank-3 or 4 `a2`,
! - rank-1 `a1` with rank-1, 3 or 4 `a2`.
!
! The name `Matmul` extends the intrinsic `MATMUL`.
! The intrinsic rank-1 and rank-2 combinations stay available.
! `Matmul_` also has these rank-1 and rank-2 combinations.
!
! Changes:
!   - 2026-12-12: `Matmul_` for two matrices, and for a matrix and a vector
!
! @note
! The contracted extents `SIZE(a1, RANK(a1))` and `SIZE(a2, 1)` should
! be equal. The routines do not check this. If they differ, they sum
! over the smaller extent and raise no error.
! @endnote

MODULE MatmulUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: Matmul
PUBLIC :: Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a vector.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 3.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 3, shape
!     `(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3))`
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{ijkl} a2_{l} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 1](|base|MatmulUtility/examples/Matmul_test_1.F90)
! - [test 14](|base|MatmulUtility/examples/Matmul_test_14.F90)
!   with unequal contracted extents
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r4_r1(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector, its only index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3))
    !! result of rank 3
  END FUNCTION matmul_r4_r1
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a vector without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1`, `dim2` and `dim3`.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{ijkl} a2_{l} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 1](|base|MatmulUtility/examples/Matmul__test_1.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r4_r1_(a1, a2, ans, dim1, dim2, dim3)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector, its only index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! result of rank 3, each extent at least the matching `dim`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extents of the result, `SIZE(a1, 1)` to `SIZE(a1, 3)`
  END SUBROUTINE matmul_r4_r1_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a rank-2 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 4.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 4, shape
!     `(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3), SIZE(a2, 2))`
!
! Formula:
!   $$ ans_{ijkm} = \sum_{l=1}^{L} a1_{ijkl} a2_{lm} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 2](|base|MatmulUtility/examples/Matmul_test_2.F90)
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r4_r2(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! second array of rank 2, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3), SIZE(a2, 2))
    !! result of rank 4
  END FUNCTION matmul_r4_r2
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a rank-2 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1` to `dim4`.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijkm} = \sum_{l=1}^{L} a1_{ijkl} a2_{lm} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 2](|base|MatmulUtility/examples/Matmul__test_2.F90)
! - [test 14](|base|MatmulUtility/examples/Matmul_test_14.F90)
!   with `SIZE(a2, 2) = 0`
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r4_r2_(a1, a2, ans, dim1, dim2, dim3, dim4)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! second array of rank 2, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! result of rank 4, each extent at least the matching `dim`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! extents of the result: `SIZE(a1, 1)` to `SIZE(a1, 3)`, `SIZE(a2, 2)`
  END SUBROUTINE matmul_r4_r2_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a rank-3 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 5.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 5, shape
!     `(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3), SIZE(a2, 2), SIZE(a2, 3))`
!
! Formula:
!   $$ ans_{ijkmn} = \sum_{l=1}^{L} a1_{ijkl} a2_{lmn} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 3](|base|MatmulUtility/examples/Matmul_test_3.F90)
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r4_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! second array of rank 3, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3), &
      & SIZE(a2, 2), SIZE(a2, 3))
    !! result of rank 5
  END FUNCTION matmul_r4_r3
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a rank-3 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4, 1:dim5)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1` to `dim5`.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijkmn} = \sum_{l=1}^{L} a1_{ijkl} a2_{lmn} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 3](|base|MatmulUtility/examples/Matmul__test_3.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r4_r3_(a1, a2, ans, dim1, dim2, dim3, dim4, &
                                       dim5)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! second array of rank 3, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :, :)
    !! result of rank 5, each extent at least the matching `dim`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4, dim5
    !! extents of the result: `SIZE(a1, 1)`, `SIZE(a1, 2)`,
    !! `SIZE(a1, 3)`, `SIZE(a2, 2)`, `SIZE(a2, 3)`
  END SUBROUTINE matmul_r4_r3_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a rank-4 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 6.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 6, shape
!     `(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3), SIZE(a2, 2), SIZE(a2, 3),
!       SIZE(a2, 4))`
!
! Formula:
!   $$ ans_{ijkmno} = \sum_{l=1}^{L} a1_{ijkl} a2_{lmno} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 4](|base|MatmulUtility/examples/Matmul_test_4.F90)
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r4_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! second array of rank 4, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3), &
      & SIZE(a2, 2), SIZE(a2, 3), SIZE(a2, 4))
    !! result of rank 6
  END FUNCTION matmul_r4_r4
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a rank-4 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only the block of `ans` with extents `dim1` to
! `dim6`. The rest of `ans` keeps its values.
! The extents of the result come back in `dim1` to `dim6`.
!
! @note
! The extents `SIZE(a1, 4)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijkmno} = \sum_{l=1}^{L} a1_{ijkl} a2_{lmno} $$
!
!   where $L$ is `SIZE(a1, 4)`.
!
! Examples
!
! - [test 4](|base|MatmulUtility/examples/Matmul__test_4.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r4_r4_(a1, a2, ans, dim1, dim2, dim3, &
                                       dim4, dim5, dim6)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first array of rank 4, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! second array of rank 4, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :, :, :)
    !! result of rank 6, each extent at least the matching `dim`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4, dim5, dim6
    !! extents of the result: `SIZE(a1, 1)`, `SIZE(a1, 2)`,
    !! `SIZE(a1, 3)`, `SIZE(a2, 2)`, `SIZE(a2, 3)`, `SIZE(a2, 4)`
  END SUBROUTINE matmul_r4_r4_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a vector.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 2.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 2, shape `(SIZE(a1, 1), SIZE(a1, 2))`
!
! Formula:
!   $$ ans_{ij} = \sum_{l=1}^{L} a1_{ijl} a2_{l} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 5](|base|MatmulUtility/examples/Matmul_test_5.F90)
! - [test 14](|base|MatmulUtility/examples/Matmul_test_14.F90)
!   with unequal contracted extents
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r3_r1(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector, its only index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2))
    !! result of rank 2
  END FUNCTION matmul_r3_r1
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a vector without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `nrow` and `ncol`.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ij} = \sum_{l=1}^{L} a1_{ijl} a2_{l} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 5](|base|MatmulUtility/examples/Matmul__test_5.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r3_r1_(a1, a2, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector, its only index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! result of rank 2, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! extents of the result, `SIZE(a1, 1)` and `SIZE(a1, 2)`
  END SUBROUTINE matmul_r3_r1_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a rank-2 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 3.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 3, shape
!     `(SIZE(a1, 1), SIZE(a1, 2), SIZE(a2, 2))`
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{ijl} a2_{lk} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 6](|base|MatmulUtility/examples/Matmul_test_6.F90)
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r3_r2(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! second array of rank 2, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), &
                     SIZE(a2, 2))
    !! result of rank 3
  END FUNCTION matmul_r3_r2
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a rank-2 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1`, `dim2` and `dim3`.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{ijl} a2_{lk} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 6](|base|MatmulUtility/examples/Matmul__test_6.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r3_r2_(a1, a2, ans, dim1, dim2, dim3)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! second array of rank 2, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! result of rank 3, at least `dim1` by `dim2` by `dim3`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extents of the result: `SIZE(a1, 1)`, `SIZE(a1, 2)`, `SIZE(a2, 2)`
  END SUBROUTINE matmul_r3_r2_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a rank-3 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 4.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 4, shape
!     `(SIZE(a1, 1), SIZE(a1, 2), SIZE(a2, 2), SIZE(a2, 3))`
!
! Formula:
!   $$ ans_{ijkm} = \sum_{l=1}^{L} a1_{ijl} a2_{lkm} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 7](|base|MatmulUtility/examples/Matmul_test_7.F90)
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r3_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! second array of rank 3, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), &
                     SIZE(a2, 2), SIZE(a2, 3))
    !! result of rank 4
  END FUNCTION matmul_r3_r3
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a rank-3 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1` to `dim4`.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijkm} = \sum_{l=1}^{L} a1_{ijl} a2_{lkm} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 7](|base|MatmulUtility/examples/Matmul__test_7.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r3_r3_(a1, a2, ans, dim1, dim2, dim3, &
                                       dim4)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! second array of rank 3, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! result of rank 4, at least `dim1` by `dim2` by `dim3` by `dim4`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! extents of the result: `SIZE(a1, 1)`, `SIZE(a1, 2)`,
    !! `SIZE(a2, 2)`, `SIZE(a2, 3)`
  END SUBROUTINE matmul_r3_r3_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a rank-4 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 5.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 5, shape
!     `(SIZE(a1, 1), SIZE(a1, 2), SIZE(a2, 2), SIZE(a2, 3), SIZE(a2, 4))`
!
! Formula:
!   $$ ans_{ijkmn} = \sum_{l=1}^{L} a1_{ijl} a2_{lkmn} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 8](|base|MatmulUtility/examples/Matmul_test_8.F90)
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r3_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! second array of rank 4, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), &
                     SIZE(a2, 2), SIZE(a2, 3), SIZE(a2, 4))
    !! result of rank 5
  END FUNCTION matmul_r3_r4
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a rank-4 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4, 1:dim5)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1` to `dim5`.
!
! @note
! The extents `SIZE(a1, 3)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijkmn} = \sum_{l=1}^{L} a1_{ijl} a2_{lkmn} $$
!
!   where $L$ is `SIZE(a1, 3)`.
!
! Examples
!
! - [test 8](|base|MatmulUtility/examples/Matmul__test_8.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r3_r4_(a1, a2, ans, dim1, dim2, dim3, &
                                       dim4, dim5)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first array of rank 3, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! second array of rank 4, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :, :)
    !! result of rank 5, at least `dim1` to `dim5` in each index
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4, dim5
    !! extents of the result: `SIZE(a1, 1)`, `SIZE(a1, 2)`,
    !! `SIZE(a2, 2)`, `SIZE(a2, 3)`, `SIZE(a2, 4)`
  END SUBROUTINE matmul_r3_r4_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-2 array with a rank-3 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 3.
!
! @note
! The extents `SIZE(a1, 2)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 3, shape
!     `(SIZE(a1, 1), SIZE(a2, 2), SIZE(a2, 3))`
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{il} a2_{ljk} $$
!
!   where $L$ is `SIZE(a1, 2)`.
!
! Examples
!
! - [test 9](|base|MatmulUtility/examples/Matmul_test_9.F90)
! - [test 14](|base|MatmulUtility/examples/Matmul_test_14.F90)
!   with unequal contracted extents
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r2_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! first array of rank 2, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! second array of rank 3, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a2, 2), SIZE(a2, 3))
    !! result of rank 3
  END FUNCTION matmul_r2_r3
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-2 array with a rank-3 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1`, `dim2` and `dim3`.
!
! @note
! The extents `SIZE(a1, 2)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{il} a2_{ljk} $$
!
!   where $L$ is `SIZE(a1, 2)`.
!
! Examples
!
! - [test 9](|base|MatmulUtility/examples/Matmul__test_9.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r2_r3_(a1, a2, ans, dim1, dim2, dim3)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! first array of rank 2, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! second array of rank 3, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! result of rank 3, at least `dim1` by `dim2` by `dim3`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extents of the result: `SIZE(a1, 1)`, `SIZE(a2, 2)`, `SIZE(a2, 3)`
  END SUBROUTINE matmul_r2_r3_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-2 array with a rank-4 array.
!
! Contracts the last index of `a1` with the first index of `a2`.
! The result `ans` has rank 4.
!
! @note
! The extents `SIZE(a1, 2)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 4, shape
!     `(SIZE(a1, 1), SIZE(a2, 2), SIZE(a2, 3), SIZE(a2, 4))`
!
! Formula:
!   $$ ans_{ijkm} = \sum_{l=1}^{L} a1_{il} a2_{ljkm} $$
!
!   where $L$ is `SIZE(a1, 2)`.
!
! Examples
!
! - [test 10](|base|MatmulUtility/examples/Matmul_test_10.F90)
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r2_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! first array of rank 2, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! second array of rank 4, its first index is contracted
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a2, 2), &
      & SIZE(a2, 3), SIZE(a2, 4))
    !! result of rank 4
  END FUNCTION matmul_r2_r4
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-2 array with a rank-4 array without allocation.
!
! Contracts the last index of `a1` with the first index of `a2`.
! This gives the same values as `Matmul`, but the result goes into
! `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1` to `dim4`.
!
! @note
! The extents `SIZE(a1, 2)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijkm} = \sum_{l=1}^{L} a1_{il} a2_{ljkm} $$
!
!   where $L$ is `SIZE(a1, 2)`.
!
! Examples
!
! - [test 10](|base|MatmulUtility/examples/Matmul__test_10.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r2_r4_(a1, a2, ans, dim1, dim2, dim3, dim4)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! first array of rank 2, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! second array of rank 4, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! result of rank 4, at least `dim1` by `dim2` by `dim3` by `dim4`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! extents of the result: `SIZE(a1, 1)`, `SIZE(a2, 2)`,
    !! `SIZE(a2, 3)`, `SIZE(a2, 4)`
  END SUBROUTINE matmul_r2_r4_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a vector.
!
! Returns the dot product of the vectors `a1` and `a2`.
! The result is a scalar.
!
! @note
! `SIZE(a1)` and `SIZE(a2)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - dot product of `a1` and `a2`
!
! Formula:
!   $$ ans = \sum_{l=1}^{L} a1_{l} a2_{l} $$
!
!   where $L$ is `SIZE(a1)`.
!
! Examples
!
! - [test 11](|base|MatmulUtility/examples/Matmul_test_11.F90)
! - [test 14](|base|MatmulUtility/examples/Matmul_test_14.F90)
!   with different sizes of the vectors
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r1_r1(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! first vector
    REAL(DFP), INTENT(IN) :: a2(:)
    !! second vector
    REAL(DFP) :: ans
    !! dot product of `a1` and `a2`
  END FUNCTION matmul_r1_r1
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a vector without allocation.
!
! Computes the dot product of the vectors `a1` and `a2`.
! This gives the same value as `Matmul`, but the result goes into
! the scalar `ans`. The routine overwrites the old value of `ans`.
!
! @note
! `SIZE(a1)` and `SIZE(a2)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Formula:
!   $$ ans = \sum_{l=1}^{L} a1_{l} a2_{l} $$
!
!   where $L$ is `SIZE(a1)`.
!
! Examples
!
! - [test 11](|base|MatmulUtility/examples/Matmul__test_11.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r1_r1_(a1, a2, ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! first vector
    REAL(DFP), INTENT(IN) :: a2(:)
    !! second vector
    REAL(DFP), INTENT(OUT) :: ans
    !! dot product of `a1` and `a2`
  END SUBROUTINE matmul_r1_r1_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a rank-3 array.
!
! Contracts the vector `a1` with the first index of the rank-3 array
! `a2`. The result `ans` has rank 2.
!
! @note
! `SIZE(a1)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 2, shape `(SIZE(a2, 2), SIZE(a2, 3))`
!
! Formula:
!   $$ ans_{ij} = \sum_{l=1}^{L} a1_{l} a2_{lij} $$
!
!   where $L$ is `SIZE(a1)`.
!
! Examples
!
! - [test 12](|base|MatmulUtility/examples/Matmul_test_12.F90)
! - [test 14](|base|MatmulUtility/examples/Matmul_test_14.F90)
!   with different sizes of the contracted index
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r1_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector, summed against the first index of `a2`
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! array of rank 3, summed over its first index
    REAL(DFP) :: ans(SIZE(a2, 2), SIZE(a2, 3))
    !! result of rank 2
  END FUNCTION matmul_r1_r3
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a rank-3 array without allocation.
!
! Contracts the vector `a1` with the first index of the rank-3 array
! `a2`. This gives the same values as `Matmul`, but the result goes
! into `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `nrow` and `ncol`.
!
! @note
! `SIZE(a1)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ij} = \sum_{l=1}^{L} a1_{l} a2_{lij} $$
!
!   where $L$ is `SIZE(a1)`.
!
! Examples
!
! - [test 12](|base|MatmulUtility/examples/Matmul__test_12.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r1_r3_(a1, a2, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector, summed against the first index of `a2`
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! array of rank 3, summed over its first index
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! result of rank 2, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! extents of the result: `SIZE(a2, 2)` and `SIZE(a2, 3)`
  END SUBROUTINE matmul_r1_r3_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                      Matmul
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a rank-4 array.
!
! Contracts the vector `a1` with the first index of the rank-4 array
! `a2`. The result `ans` has rank 3.
!
! @note
! `SIZE(a1)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - rank 3, shape
!     `(SIZE(a2, 2), SIZE(a2, 3), SIZE(a2, 4))`
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{l} a2_{lijk} $$
!
!   where $L$ is `SIZE(a1)`.
!
! Examples
!
! - [test 13](|base|MatmulUtility/examples/Matmul_test_13.F90)
! - [test 14](|base|MatmulUtility/examples/Matmul_test_14.F90)
!   with an empty `a1`
!
! See also: [[Matmul_]]

INTERFACE Matmul
  MODULE PURE FUNCTION matmul_r1_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector, summed against the first index of `a2`
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! array of rank 4, summed over its first index
    REAL(DFP) :: ans(SIZE(a2, 2), SIZE(a2, 3), SIZE(a2, 4))
    !! result of rank 3
  END FUNCTION matmul_r1_r4
END INTERFACE Matmul

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a rank-4 array without allocation.
!
! Contracts the vector `a1` with the first index of the rank-4 array
! `a2`. This gives the same values as `Matmul`, but the result goes
! into `ans`. The routine does not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:dim1, 1:dim2, 1:dim3)`.
! The rest of `ans` keeps its values.
! The extents of the result come back in `dim1`, `dim2` and `dim3`.
!
! @note
! `SIZE(a1)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ijk} = \sum_{l=1}^{L} a1_{l} a2_{lijk} $$
!
!   where $L$ is `SIZE(a1)`.
!
! Examples
!
! - [test 13](|base|MatmulUtility/examples/Matmul__test_13.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r1_r4_(a1, a2, ans, dim1, dim2, dim3)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector, summed against the first index of `a2`
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! array of rank 4, summed over its first index
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! result of rank 3, at least `dim1` by `dim2` by `dim3`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extents of the result: `SIZE(a2, 2)`, `SIZE(a2, 3)`, `SIZE(a2, 4)`
  END SUBROUTINE matmul_r1_r4_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Matrix-matrix product without allocation.
!
! Multiplies the matrices `a1` and `a2`. It gives the same values as the
! intrinsic `MATMUL`, but the result goes into `ans`. The routine does
! not allocate memory.
!
! The caller allocates `ans`. It may be larger than the result.
! The routine writes only `ans(1:nrow, 1:ncol)`.
! The rest of `ans` keeps its values.
!
! @note
! The extents `SIZE(a1, 2)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller extent and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{ij} = \sum_{l=1}^{L} a1_{il} a2_{lj} $$
!
!   where $L$ is `SIZE(a1, 2)`.
!
! Examples
!
! - [test 14](|base|MatmulUtility/examples/Matmul__test_14.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r2_r2_(a1, a2, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! first matrix, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! second matrix, its first index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! product, at least `nrow` by `ncol`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! extents of the result: `SIZE(a1, 1)` and `SIZE(a2, 2)`
  END SUBROUTINE matmul_r2_r2_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Matrix-vector product without allocation.
!
! Multiplies the matrix `a1` with the vector `a2`. It gives the same
! values as the intrinsic `MATMUL`, but the result goes into `ans`. The
! routine does not allocate memory.
!
! The routine writes only `ans(1:tsize)`.
! The rest of `ans` keeps its values.
!
! @note
! `SIZE(a1, 2)` and `SIZE(a2)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{i} = \sum_{l=1}^{L} a1_{il} a2_{l} $$
!
!   where $L$ is `SIZE(a1, 2)`.
!
! Examples
!
! - [test 14](|base|MatmulUtility/examples/Matmul__test_14.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r2_r1_(a1, a2, ans, tsize)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! matrix, its last index is contracted
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector, its only index is contracted
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! product, `SIZE(ans) >= tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `SIZE(a1, 1)`
  END SUBROUTINE matmul_r2_r1_
END INTERFACE Matmul_

!----------------------------------------------------------------------------
!                                                                     Matmul_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Vector-matrix product without allocation.
!
! Multiplies the vector `a1` with the matrix `a2`. It gives the same
! values as the intrinsic `MATMUL`, but the result goes into `ans`. The
! routine does not allocate memory.
!
! The routine writes only `ans(1:tsize)`.
! The rest of `ans` keeps its values.
!
! @note
! `SIZE(a1)` and `SIZE(a2, 1)` should be equal.
! The routine does not check this. If they differ, it sums over
! the smaller size and raises no error.
! @endnote
!
! Formula:
!   $$ ans_{j} = \sum_{l=1}^{L} a1_{l} a2_{lj} $$
!
!   where $L$ is `SIZE(a1)`.
!
! Examples
!
! - [test 14](|base|MatmulUtility/examples/Matmul__test_14.F90)
!
! See also: [[Matmul]]

INTERFACE Matmul_
  MODULE PURE SUBROUTINE matmul_r1_r2_(a1, a2, ans, tsize)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector, summed against the first index of `a2`
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! matrix, summed over its first index
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! product, `SIZE(ans) >= tsize`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `SIZE(a2, 2)`
  END SUBROUTINE matmul_r1_r2_
END INTERFACE Matmul_

END MODULE MatmulUtility
