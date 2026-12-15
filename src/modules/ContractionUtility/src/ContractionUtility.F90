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
! summary: Tensor contraction utilities for arrays of rank 1 to 4.
!
! This module provides pure functions that contract two real arrays of
! rank 1 to 4. A contraction sums the products of the two arrays over
! their shared indices. All arrays have kind `REAL(DFP)`.
!
! The generic interface `Contraction` picks the specific function from
! the ranks of its two arguments.
!
! ```fortran
! ans = Contraction(a1, a2)
! ```
!
! In the table, `r0` is a scalar, `r1` a vector and `r2` a matrix.
! The names `r3` and `r4` stand for arrays of rank 3 and 4.
!
! | a1   | a2   | ans  |
! | ---- | ---- | ---- |
! | `r1` | `r1` | `r0` |
! | `r1` | `r2` | `r1` |
! | `r1` | `r3` | `r2` |
! | `r1` | `r4` | `r3` |
! | `r2` | `r1` | `r1` |
! | `r2` | `r2` | `r0` |
! | `r2` | `r3` | `r1` |
! | `r2` | `r4` | `r2` |
! | `r3` | `r1` | `r2` |
! | `r3` | `r2` | `r1` |
! | `r3` | `r3` | `r0` |
! | `r3` | `r4` | `r1` |
! | `r4` | `r1` | `r3` |
! | `r4` | `r2` | `r2` |
! | `r4` | `r3` | `r1` |
! | `r4` | `r4` | `r0` |
!
! Each function documents the sum it computes.
!
! @note
! The extents of the contracted dimensions can differ.
! Then the sum uses only the indices that both arrays have.
! @endnote
!
! Changes:
!   - 2026-12-12: all functions accept contracted extents that differ
!
! Examples
!
! - [test 1](|base|ContractionUtility/examples/Contraction_test_1.F90)
!   for `r4` and `r1`
! - [test 17](|base|ContractionUtility/examples/Contraction_test_17.F90)
!   for extents that differ
MODULE ContractionUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a vector, giving a rank-3 array.
!
! Sums the product of `a1` and `a2` over the last index of `a1`.
! The result has the shape of `a1` without its last dimension.
!
! `SIZE(a2)` should equal `SIZE(a1, 4)`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` rank-3 array
!
! Formula:
!
!   $$\mathrm{ans}(i,j,k) = \sum_{l} a_1(i,j,k,l)\, a_2(l)$$
!
! Examples
!
! - [test 1](|base|ContractionUtility/examples/Contraction_test_1.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r4_r1(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! rank-4 array with indices (i,j,k,l)
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector over index l, `SIZE(a2) = SIZE(a1, 4)`
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2), SIZE(a1, 3))
    !! rank-3 array over indices (i,j,k)
  END FUNCTION Contraction_r4_r1
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a matrix, giving a matrix.
!
! Sums the product of `a1` and `a2` over the last two indices of `a1`.
! The result is a matrix over the first two indices of `a1`.
!
! The shape of `a2` should equal the last two dimensions of `a1`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` matrix
!
! Formula:
!
!   $$\mathrm{ans}(i,j) = \sum_{k,l} a_1(i,j,k,l)\, a_2(k,l)$$
!
! Examples
!
! - [test 2](|base|ContractionUtility/examples/Contraction_test_2.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r4_r2(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! rank-4 array with indices (i,j,k,l)
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! matrix over indices (k,l)
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2))
    !! matrix over indices (i,j)
  END FUNCTION Contraction_r4_r2
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-4 array with a rank-3 array, giving a vector.
!
! Sums the product of `a1` and `a2` over the last three indices of `a1`.
! The result is a vector over the first index of `a1`.
!
! The shape of `a2` should equal the last three dimensions of `a1`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` vector
!
! Formula:
!
!   $$\mathrm{ans}(i) = \sum_{j,k,l} a_1(i,j,k,l)\, a_2(j,k,l)$$
!
! Examples
!
! - [test 3](|base|ContractionUtility/examples/Contraction_test_3.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r4_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! rank-4 array with indices (i,j,k,l)
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! rank-3 array over indices (j,k,l)
    REAL(DFP) :: ans(SIZE(a1, 1))
    !! vector over index i, of size `SIZE(a1, 1)`
  END FUNCTION Contraction_r4_r3
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts two rank-4 arrays over all indices, giving a scalar.
!
! Sums the product of `a1` and `a2` over all four indices.
!
! `a1` and `a2` should have the same shape.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` scalar
!
! Formula:
!
!   $$\mathrm{ans} = \sum_{i,j,k,l} a_1(i,j,k,l)\, a_2(i,j,k,l)$$
!
! Examples
!
! - [test 4](|base|ContractionUtility/examples/Contraction_test_4.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r4_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :, :)
    !! first rank-4 array
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! second rank-4 array, same shape as `a1`
    REAL(DFP) :: ans
    !! sum of the products of all entries
  END FUNCTION Contraction_r4_r4
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                   Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a vector, giving a matrix.
!
! Sums the product of `a1` and `a2` over the last index of `a1`.
! The result is a matrix over the first two indices of `a1`.
!
! `SIZE(a2)` should equal `SIZE(a1, 3)`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` matrix
!
! Formula:
!
!   $$\mathrm{ans}(i,j) = \sum_{k} a_1(i,j,k)\, a_2(k)$$
!
! Examples
!
! - [test 5](|base|ContractionUtility/examples/Contraction_test_5.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r3_r1(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! rank-3 array with indices (i,j,k)
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector over index k, `SIZE(a2) = SIZE(a1, 3)`
    REAL(DFP) :: ans(SIZE(a1, 1), SIZE(a1, 2))
    !! matrix over indices (i,j)
  END FUNCTION Contraction_r3_r1
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a matrix, giving a vector.
!
! Sums the product of `a1` and `a2` over the last two indices of `a1`.
! The result is a vector over the first index of `a1`.
!
! The shape of `a2` should equal the last two dimensions of `a1`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` vector
!
! Formula:
!
!   $$\mathrm{ans}(i) = \sum_{j,k} a_1(i,j,k)\, a_2(j,k)$$
!
! Examples
!
! - [test 6](|base|ContractionUtility/examples/Contraction_test_6.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r3_r2(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! rank-3 array with indices (i,j,k)
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! matrix over indices (j,k)
    REAL(DFP) :: ans(SIZE(a1, 1))
    !! vector over index i, of size `SIZE(a1, 1)`
  END FUNCTION Contraction_r3_r2
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts two rank-3 arrays over all indices, giving a scalar.
!
! Sums the product of `a1` and `a2` over all three indices.
!
! `a1` and `a2` should have the same shape.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` scalar
!
! Formula:
!
!   $$\mathrm{ans} = \sum_{i,j,k} a_1(i,j,k)\, a_2(i,j,k)$$
!
! Examples
!
! - [test 7](|base|ContractionUtility/examples/Contraction_test_7.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r3_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! first rank-3 array
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! second rank-3 array, same shape as `a1`
    REAL(DFP) :: ans
    !! sum of the products of all entries
  END FUNCTION Contraction_r3_r3
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a rank-3 array with a rank-4 array, giving a vector.
!
! Sums the product of `a1` and `a2` over the first three indices of `a2`.
! The result is a vector over the last index of `a2`.
!
! The shape of `a1` should equal the first three dimensions of `a2`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` vector
!
! Formula:
!
!   $$\mathrm{ans}(l) = \sum_{i,j,k} a_1(i,j,k)\, a_2(i,j,k,l)$$
!
! Examples
!
! - [test 8](|base|ContractionUtility/examples/Contraction_test_8.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r3_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :, :)
    !! rank-3 array with indices (i,j,k)
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! rank-4 array with indices (i,j,k,l)
    REAL(DFP) :: ans(SIZE(a2, 4))
    !! vector over index l, of size `SIZE(a2, 4)`
  END FUNCTION Contraction_r3_r4
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                   Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a matrix with a vector, giving a vector.
!
! Sums the product of `a1` and `a2` over the second index of `a1`.
! This is the matrix-vector product.
!
! `SIZE(a2)` should equal `SIZE(a1, 2)`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` vector
!
! Formula:
!
!   $$\mathrm{ans}(i) = \sum_{j} a_1(i,j)\, a_2(j)$$
!
! Examples
!
! - [test 9](|base|ContractionUtility/examples/Contraction_test_9.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r2_r1(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! matrix with indices (i,j)
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector over index j, `SIZE(a2) = SIZE(a1, 2)`
    REAL(DFP) :: ans(SIZE(a1, 1))
    !! vector over index i, `SIZE(ans) = SIZE(a1, 1)`
  END FUNCTION Contraction_r2_r1
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts two matrices over all indices, giving a scalar.
!
! Sums the product of `a1` and `a2` over both indices.
! This is the Frobenius inner product.
!
! `a1` and `a2` should have the same shape.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` scalar
!
! Formula:
!
!   $$\mathrm{ans} = \sum_{i,j} a_1(i,j)\, a_2(i,j)$$
!
! Examples
!
! - [test 10](|base|ContractionUtility/examples/Contraction_test_10.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r2_r2(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! matrix with indices (i,j)
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! matrix with indices (i,j), same shape as `a1`
    REAL(DFP) :: ans
    !! scalar result
  END FUNCTION Contraction_r2_r2
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a matrix with a rank-3 array, giving a vector.
!
! Sums the product of `a1` and `a2` over the first two indices of `a2`.
! The result has one entry for each index k.
!
! The first two dimensions of `a2` should match the shape of `a1`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` vector
!
! Formula:
!
!   $$\mathrm{ans}(k) = \sum_{i,j} a_1(i,j)\, a_2(i,j,k)$$
!
! Examples
!
! - [test 11](|base|ContractionUtility/examples/Contraction_test_11.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r2_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! matrix with indices (i,j)
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! rank-3 array with indices (i,j,k)
    REAL(DFP) :: ans(SIZE(a2, 3))
    !! vector over index k, `SIZE(ans) = SIZE(a2, 3)`
  END FUNCTION Contraction_r2_r3
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a matrix with a rank-4 array, giving a matrix.
!
! Sums the product of `a1` and `a2` over the first two indices of `a2`.
! The result has the last two dimensions of `a2`.
!
! The first two dimensions of `a2` should match the shape of `a1`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` matrix
!
! Formula:
!
!   $$\mathrm{ans}(k,l) = \sum_{i,j} a_1(i,j)\, a_2(i,j,k,l)$$
!
! Examples
!
! - [test 12](|base|ContractionUtility/examples/Contraction_test_12.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r2_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:, :)
    !! matrix with indices (i,j)
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! rank-4 array with indices (i,j,k,l)
    REAL(DFP) :: ans(SIZE(a2, 3), SIZE(a2, 4))
    !! matrix over indices (k,l)
  END FUNCTION Contraction_r2_r4
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                   Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts two vectors, giving a scalar.
!
! Sums the product of `a1` and `a2` over their only index.
! This is the dot product.
!
! `a1` and `a2` should have the same size.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` scalar
!
! Formula:
!
!   $$\mathrm{ans} = \sum_{i} a_1(i)\, a_2(i)$$
!
! Examples
!
! - [test 13](|base|ContractionUtility/examples/Contraction_test_13.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r1_r1(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector over index i
    REAL(DFP), INTENT(IN) :: a2(:)
    !! vector over index i, `SIZE(a2) = SIZE(a1)`
    REAL(DFP) :: ans
    !! scalar result
  END FUNCTION Contraction_r1_r1
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a matrix, giving a vector.
!
! Sums the product of `a1` and `a2` over the first index of `a2`.
! This is the product of a row vector and a matrix.
!
! `SIZE(a1)` should equal `SIZE(a2, 1)`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` vector
!
! Formula:
!
!   $$\mathrm{ans}(j) = \sum_{i} a_1(i)\, a_2(i,j)$$
!
! Examples
!
! - [test 14](|base|ContractionUtility/examples/Contraction_test_14.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r1_r2(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector over index i
    REAL(DFP), INTENT(IN) :: a2(:, :)
    !! matrix with indices (i,j), `SIZE(a2, 1) = SIZE(a1)`
    REAL(DFP) :: ans(SIZE(a2, 2))
    !! vector over index j, `SIZE(ans) = SIZE(a2, 2)`
  END FUNCTION Contraction_r1_r2
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a rank-3 array, giving a matrix.
!
! Sums the product of `a1` and `a2` over the first index of `a2`.
! The result has the last two dimensions of `a2`.
!
! `SIZE(a1)` should equal `SIZE(a2, 1)`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` matrix
!
! Formula:
!
!   $$\mathrm{ans}(j,k) = \sum_{i} a_1(i)\, a_2(i,j,k)$$
!
! Examples
!
! - [test 15](|base|ContractionUtility/examples/Contraction_test_15.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r1_r3(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector over index i
    REAL(DFP), INTENT(IN) :: a2(:, :, :)
    !! rank-3 array with indices (i,j,k), `SIZE(a2, 1) = SIZE(a1)`
    REAL(DFP) :: ans(SIZE(a2, 2), SIZE(a2, 3))
    !! matrix over indices (j,k)
  END FUNCTION Contraction_r1_r3
END INTERFACE Contraction

!----------------------------------------------------------------------------
!                                                    Contraction@Contraction
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-04-03
! summary: Contracts a vector with a rank-4 array, giving a rank-3 array.
!
! Sums the product of `a1` and `a2` over the first index of `a2`.
! The result has the last three dimensions of `a2`.
!
! `SIZE(a1)` should equal `SIZE(a2, 1)`.
! If not, the sum uses only the indices that both arrays have.
!
! Returns:
!   `ans` : `REAL(DFP)` rank-3 array
!
! Formula:
!
!   $$\mathrm{ans}(j,k,l) = \sum_{i} a_1(i)\, a_2(i,j,k,l)$$
!
! Examples
!
! - [test 16](|base|ContractionUtility/examples/Contraction_test_16.F90)
!
! See also: [[Contraction]]
INTERFACE Contraction
  MODULE PURE FUNCTION Contraction_r1_r4(a1, a2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a1(:)
    !! vector over index i
    REAL(DFP), INTENT(IN) :: a2(:, :, :, :)
    !! rank-4 array with indices (i,j,k,l), `SIZE(a2, 1) = SIZE(a1)`
    REAL(DFP) :: ans(SIZE(a2, 2), SIZE(a2, 3), SIZE(a2, 4))
    !! rank-3 array over indices (j,k,l)
  END FUNCTION Contraction_r1_r4
END INTERFACE Contraction

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ContractionUtility
