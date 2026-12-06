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
! You should have received a COPY of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

!> author: Vikas Sharma, Ph. D.
! date: 7 March 2021
! summary: This module contains BLAS1 methods

MODULE RealVector_Blas1Methods
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64

IMPLICIT NONE
PRIVATE

PUBLIC :: ASUM
PUBLIC :: AXPY
PUBLIC :: COPY
PUBLIC :: Compact
PUBLIC :: DOT_PRODUCT
PUBLIC :: NORM2
PUBLIC :: NORM1
PUBLIC :: NORMi
PUBLIC :: SWAP
PUBLIC :: SCAL
PUBLIC :: PMUL
PUBLIC :: PDIV
PUBLIC :: Reciprocal

!----------------------------------------------------------------------------
!                                                                 ASUM@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Returns the sum of absolute values of a [[RealVector_]]
!
! This function returns the sum of the absolute values of all entries
! of `obj`. This is the l1 norm of the vector.
!
! Formula:
!   $$ ans = \sum_{i=1}^{N} \left| obj_i \right| $$
!
! Returns:
!   ans : REAL(DFP) - sum of absolute values
!
! Examples
!
! - [test 1](|base|RealVector/examples/ASUM_test_1.F90)
!
! See also: [[ASUMvector]]

INTERFACE ASUM
  MODULE FUNCTION ASUMScalar(obj) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! vector
    REAL(DFP) :: ans
    !! sum of absolute values of the entries
  END FUNCTION ASUMScalar
END INTERFACE ASUM

!----------------------------------------------------------------------------
!                                                                 ASUM@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Returns the sum of absolute values of an array of
!   [[RealVector_]]
!
! This function returns the sum of the absolute values of all entries
! of all vectors in `obj`.
!
! Formula:
!   $$ ans = \sum_{k=1}^{m} \sum_{i=1}^{N_k} \left| obj_{k,i} \right| $$
!
! Returns:
!   ans : REAL(DFP) - sum of absolute values
!
! Examples
!
! - [test 1](|base|RealVector/examples/ASUM_test_1.F90)
! - [test 2](|base|RealVector/examples/ASUM_test_2.F90)
!
! See also: [[ASUMScalar]]

INTERFACE ASUM
  MODULE FUNCTION ASUMvector(obj) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj(:)
    !! array of vectors
    REAL(DFP) :: ans
    !! sum of absolute values of all entries
  END FUNCTION ASUMvector
END INTERFACE ASUM

!----------------------------------------------------------------------------
!                                                                  AXPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-08
! summary: Computes `Y = Y + A * X` for two [[RealVector_]]
!
! This subroutine adds `A * X` to `Y`. Here `A` is a single real number.
!
! @note
! `X` and `Y` must have the same size.
! @endnote
!
! Formula:
!   $$ Y = Y + A X $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/AXPY_test_1.F90)
!
! See also: [[scalarAXPYintrinsic]], [[vectorAXPYvector]]

INTERFACE AXPY
  MODULE SUBROUTINE scalarAXPYscalar(X, Y, A)
    CLASS(RealVector_), INTENT(IN) :: X
    !! vector to scale
    CLASS(RealVector_), INTENT(INOUT) :: Y
    !! vector to update, `SIZE(Y) = SIZE(X)`
    REAL(DFP), INTENT(IN) :: A
    !! scale factor
  END SUBROUTINE scalarAXPYscalar
END INTERFACE AXPY

!----------------------------------------------------------------------------
!                                                                  AXPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-08
! summary: Computes `Y = Y + A * X` for a real array `X` and a
!   [[RealVector_]] `Y`
!
! This subroutine adds `A * X` to `Y`.
! Here `X` is a plain real array and `A` is a single real number.
!
! @note
! `X` and `Y` must have the same size.
! @endnote
!
! Formula:
!   $$ Y = Y + A X $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/AXPY_test_1.F90)
!
! See also: [[scalarAXPYscalar]]

INTERFACE AXPY
  MODULE SUBROUTINE scalarAXPYintrinsic(X, Y, A)
    REAL(DFP), INTENT(IN) :: X(:)
    !! array to scale
    CLASS(RealVector_), INTENT(INOUT) :: Y
    !! vector to update, `SIZE(Y) = SIZE(X)`
    REAL(DFP), INTENT(IN) :: A
    !! scale factor
  END SUBROUTINE scalarAXPYintrinsic
END INTERFACE AXPY

!----------------------------------------------------------------------------
!                                                                  AXPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-08
! summary: Computes `Y(i) = Y(i) + A(i) * X(i)` for arrays of
!   [[RealVector_]]
!
! This subroutine adds `A(i) * X(i)` to `Y(i)` for each `i`.
! Each `A(i)` is a single real number.
!
! @note
! `X`, `Y` and `A` must have the same size.
! `X(i)` and `Y(i)` must have the same length.
! @endnote
!
! Formula:
!   $$ Y_i = Y_i + A_i X_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/AXPY_test_1.F90)
!
! See also: [[scalarAXPYscalar]]

INTERFACE AXPY
  MODULE SUBROUTINE vectorAXPYvector(X, Y, A)
    CLASS(RealVector_), INTENT(IN) :: X(:)
    !! vectors to scale, `SIZE(X) = SIZE(A)`
    CLASS(RealVector_), INTENT(INOUT) :: Y(:)
    !! vectors to update, `SIZE(Y) = SIZE(X)`
    REAL(DFP), INTENT(IN) :: A(:)
    !! scale factors, one for each pair `X(i)`, `Y(i)`
  END SUBROUTINE vectorAXPYvector
END INTERFACE AXPY

!----------------------------------------------------------------------------
!                                                                 COPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Copies a [[RealVector_]] into another, `Y = X`
!
! This subroutine copies `X` into `Y`.
! `Y` takes the size of `X`, so it needs no allocation before the call.
! `Y` also takes the total dimension of `X`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/COPY_test_1.F90)
! - [test 2](|base|RealVector/examples/COPY_test_2.F90)
! - [test 3](|base|RealVector/examples/COPY_test_3.F90)
!
! See also: [[scalarCOPYintrinsic_1a]], [[intrinsicCOPYscalar_1a]]

INTERFACE COPY
  MODULE SUBROUTINE scalarCOPYscalar(Y, X)
    TYPE(RealVector_), INTENT(INOUT) :: Y
    !! destination vector, resized to the size of `X`
    CLASS(RealVector_), INTENT(IN) :: X
    !! source vector
  END SUBROUTINE scalarCOPYscalar
END INTERFACE COPY

!----------------------------------------------------------------------------
!                                                                 COPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Copies a single precision real array into a [[RealVector_]]
!
! This subroutine copies the `REAL32` array `X` into `Y`, that is
! `Y = X`. `Y` takes the size of `X`.
! The assignment casts each value of `X` to the real kind of `Y`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/COPY_test_1.F90)
!
! See also: [[scalarCOPYintrinsic_1b]], [[scalarCOPYscalar]]

INTERFACE COPY
  MODULE SUBROUTINE scalarCOPYintrinsic_1a(Y, X)
    CLASS(RealVector_), INTENT(INOUT) :: Y
    !! destination vector, resized to the size of `X`
    REAL(REAL32), INTENT(IN) :: X(:)
    !! source array
  END SUBROUTINE scalarCOPYintrinsic_1a
END INTERFACE COPY

!----------------------------------------------------------------------------
!                                                                 COPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Copies a double precision real array into a [[RealVector_]]
!
! This subroutine copies the `REAL64` array `X` into `Y`, that is
! `Y = X`. `Y` takes the size of `X`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/COPY_test_1.F90)
!
! See also: [[scalarCOPYintrinsic_1a]]

INTERFACE COPY
  MODULE SUBROUTINE scalarCOPYintrinsic_1b(Y, X)
    CLASS(RealVector_), INTENT(INOUT) :: Y
    !! destination vector, resized to the size of `X`
    REAL(REAL64), INTENT(IN) :: X(:)
    !! source array
  END SUBROUTINE scalarCOPYintrinsic_1b
END INTERFACE COPY

!----------------------------------------------------------------------------
!                                                                 COPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Copies a [[RealVector_]] into a single precision real array
!
! This subroutine copies `X` into the `REAL32` array `Y`, that is
! `Y = X`. `Y` is allocatable and takes the size of `X`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/COPY_test_1.F90)
!
! See also: [[intrinsicCOPYscalar_1b]], [[scalarCOPYscalar]]

INTERFACE COPY
  MODULE SUBROUTINE intrinsicCOPYscalar_1a(Y, X)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! destination array, resized to the size of `X`
    CLASS(RealVector_), INTENT(IN) :: X
    !! source vector
  END SUBROUTINE intrinsicCOPYscalar_1a
END INTERFACE COPY

!----------------------------------------------------------------------------
!                                                                 COPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Copies a [[RealVector_]] into a double precision real array
!
! This subroutine copies `X` into the `REAL64` array `Y`, that is
! `Y = X`. `Y` is allocatable and takes the size of `X`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/COPY_test_1.F90)
!
! See also: [[intrinsicCOPYscalar_1a]]

INTERFACE COPY
  MODULE SUBROUTINE intrinsicCOPYscalar_1b(Y, X)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: Y(:)
    !! destination array, resized to the size of `X`
    CLASS(RealVector_), INTENT(IN) :: X
    !! source vector
  END SUBROUTINE intrinsicCOPYscalar_1b
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 COPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Copies a vector of [[RealVector_]] into another, `Y = X`
!
! This subroutine copies each entry `X(i)` into `Y(i)`.
! `Y` takes the size of `X`, and each `Y(i)` takes the size of `X(i)`.
! Each `Y(i)` also takes the total dimension of `X(i)`.
!
! Examples
!
! - [test 2](|base|RealVector/examples/COPY_test_2.F90)
! - [test 3](|base|RealVector/examples/COPY_test_3.F90)
!
! See also: [[scalarCOPYvector]], [[scalarCOPYscalar]]

INTERFACE COPY
  MODULE SUBROUTINE vectorCOPYvector(Y, X)
    TYPE(RealVector_), INTENT(INOUT), ALLOCATABLE :: Y(:)
    !! destination vectors, resized to the size of `X`
    CLASS(RealVector_), INTENT(IN) :: X(:)
    !! source vectors
  END SUBROUTINE vectorCOPYvector
END INTERFACE COPY

!----------------------------------------------------------------------------
!                                                                 COPY@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Joins a vector of [[RealVector_]] into one [[RealVector_]]
!
! This subroutine copies the values of `X(1)`, `X(2)`, ... one after
! another into `Y`.
! `Y` takes the total size of all entries of `X`.
!
! Examples
!
! - [test 2](|base|RealVector/examples/COPY_test_2.F90)
!
! See also: [[vectorCOPYvector]]

INTERFACE COPY
  MODULE SUBROUTINE scalarCOPYvector(Y, X)
    TYPE(RealVector_), INTENT(INOUT) :: Y
    !! destination vector, resized to the total size of `X`
    CLASS(RealVector_), INTENT(IN) :: X(:)
    !! source vectors
  END SUBROUTINE scalarCOPYvector
END INTERFACE COPY

!----------------------------------------------------------------------------
!                                                            Compact@BLAS1V
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Shrinks a real array to its first `row` entries
!
! This subroutine keeps the first `row` entries of `Val`.
! The array shrinks to size `row`, with lower bound 1.
! If `SIZE(Val)` is not larger than `row`, `Val` does not change.
! If `Val` is not allocated, it does not change.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Compact_test_1.F90)
! - [test 2](|base|RealVector/examples/Compact_test_2.F90)
!   uses an unallocated array and a lower bound of 0
!
! See also: [[Compact_int_1]]

INTERFACE Compact
  MODULE SUBROUTINE Compact_real_1(Val, row)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: Val(:)
    !! array to shrink
    INTEGER(I4B), INTENT(IN) :: row
    !! number of entries to keep
  END SUBROUTINE Compact_real_1
END INTERFACE Compact

!----------------------------------------------------------------------------
!                                                            Compact@BLAS1V
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Shrinks an integer array to its first `row` entries
!
! This subroutine keeps the first `row` entries of `Val`.
! The array shrinks to size `row`, with lower bound 1.
! If `SIZE(Val)` is not larger than `row`, `Val` does not change.
! If `Val` is not allocated, it does not change.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Compact_test_1.F90)
! - [test 2](|base|RealVector/examples/Compact_test_2.F90)
!   uses an unallocated array
!
! See also: [[Compact_real_1]]

INTERFACE Compact
  MODULE SUBROUTINE Compact_int_1(Val, row)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: Val(:)
    !! array to shrink
    INTEGER(I4B), INTENT(IN) :: row
    !! number of entries to keep
  END SUBROUTINE Compact_int_1
END INTERFACE Compact

!----------------------------------------------------------------------------
!                                                                 DOT@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Dot product of two [[RealVector_]]
!
! This function returns the dot product of `obj1` and `obj2`.
! The two vectors must have the same size.
!
! Returns:
!   ans : REAL(DFP) - dot product
!
! Formula:
!   $$ ans = \sum_{i=1}^{n} a_i b_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/DOT_PRODUCT_test_1.F90)
!
! See also: [[scalarDOTintrinsic]], [[vectorDOTvector]]

INTERFACE DOT_PRODUCT
  MODULE PURE FUNCTION scalarDOTscalar(obj1, obj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj1
    !! first vector
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! second vector, `SIZE(obj2) = SIZE(obj1)`
    REAL(DFP) :: ans
    !! dot product
  END FUNCTION scalarDOTscalar
END INTERFACE DOT_PRODUCT

!----------------------------------------------------------------------------
!                                                                 DOT@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Dot product of a [[RealVector_]] and a real array
!
! This function returns the dot product of `obj` and `Val`.
! `Val` must have the same size as `obj`.
!
! Returns:
!   ans : REAL(DFP) - dot product
!
! Formula:
!   $$ ans = \sum_{i=1}^{n} a_i b_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/DOT_PRODUCT_test_1.F90)
!
! See also: [[scalarDOTscalar]]

INTERFACE DOT_PRODUCT
  MODULE PURE FUNCTION scalarDOTintrinsic(obj, Val) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! vector
    REAL(DFP), INTENT(IN) :: Val(:)
    !! real array, `SIZE(Val) = SIZE(obj)`
    REAL(DFP) :: ans
    !! dot product
  END FUNCTION scalarDOTintrinsic
END INTERFACE DOT_PRODUCT

!----------------------------------------------------------------------------
!                                                                 DOT@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Dot product of two vectors of [[RealVector_]]
!
! This function returns the sum of the dot products of matching entries
! of `obj1` and `obj2`.
! Both must have the same size. Matching entries must have the same size.
!
! Returns:
!   ans : REAL(DFP) - sum of the dot products
!
! Formula:
!   $$ ans = \sum_{i=1}^{m} \mathbf{a}_i \cdot \mathbf{b}_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/DOT_PRODUCT_test_1.F90)
!
! See also: [[scalarDOTscalar]]

INTERFACE DOT_PRODUCT
  MODULE PURE FUNCTION vectorDOTvector(obj1, obj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj1(:)
    !! first vector of vectors
    CLASS(RealVector_), INTENT(IN) :: obj2(:)
    !! second vector of vectors, `SIZE(obj2) = SIZE(obj1)`
    REAL(DFP) :: ans
    !! sum of the dot products
  END FUNCTION vectorDOTvector
END INTERFACE DOT_PRODUCT

!----------------------------------------------------------------------------
!                                                                 DOT@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Dot product of a vector of [[RealVector_]] and a [[RealVector_]]
!
! This function returns the sum of the dot products of each entry of
! `obj1` with `obj2`.
! `obj2` and every entry of `obj1` must have the same size.
!
! Returns:
!   ans : REAL(DFP) - sum of the dot products
!
! Formula:
!   $$ ans = \sum_{i=1}^{m} \mathbf{a}_i \cdot \mathbf{b} $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/DOT_PRODUCT_test_1.F90)
!
! See also: [[scalarDOTvector]]

INTERFACE DOT_PRODUCT
  MODULE PURE FUNCTION vectorDOTscalar(obj1, obj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj1(:)
    !! vector of vectors
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! single vector
    REAL(DFP) :: ans
    !! sum of the dot products
  END FUNCTION vectorDOTscalar
END INTERFACE DOT_PRODUCT

!----------------------------------------------------------------------------
!                                                                 DOT@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:    25 Feb 2021
! summary: Dot product of a [[RealVector_]] and a vector of [[RealVector_]]
!
! This function returns the sum of the dot products of `obj1` with
! each entry of `obj2`.
! `obj1` and every entry of `obj2` must have the same size.
!
! Returns:
!   ans : REAL(DFP) - sum of the dot products
!
! Formula:
!   $$ ans = \sum_{i=1}^{m} \mathbf{a} \cdot \mathbf{b}_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/DOT_PRODUCT_test_1.F90)
!
! See also: [[vectorDOTscalar]]

INTERFACE DOT_PRODUCT
  MODULE PURE FUNCTION scalarDOTvector(obj1, obj2) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj1
    !! single vector
    CLASS(RealVector_), INTENT(IN) :: obj2(:)
    !! vector of vectors
    REAL(DFP) :: ans
    !! sum of the dot products
  END FUNCTION scalarDOTvector
END INTERFACE DOT_PRODUCT

!----------------------------------------------------------------------------
!                                                                Norm2@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:    25 Feb 2021
! summary: Returns the Euclidean norm of a [[RealVector_]]
!
! This function returns the L2 norm of the values stored in `obj`.
!
! Returns:
!   ans : REAL(DFP) - Euclidean norm of `obj`
!
! Formula:
!   $$ ans = \sqrt{\sum_{i=1}^{n} v_i^2} $$
!
! Examples
!
! - [test 3](|base|RealVector/examples/Norm2_test_3.F90)
!
! See also: [[NRM2vector]]

INTERFACE NORM2
  MODULE PURE FUNCTION NRM2scalar(obj) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! input vector
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION NRM2scalar
END INTERFACE NORM2

!----------------------------------------------------------------------------
!                                                                Norm2@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Returns the Euclidean norm of an array of [[RealVector_]]
!
! This function returns the L2 norm of all values stored in `obj`.
! It treats the values of all vectors in `obj` as one long vector.
!
! Returns:
!   ans : REAL(DFP) - Euclidean norm of `obj`
!
! Formula:
!   $$ ans = \sqrt{\sum_{k} \sum_{i} (obj(k)_i)^2} $$
!
! Examples
!
! - [test 3](|base|RealVector/examples/Norm2_test_3.F90)
!
! See also: [[NRM2scalar]]

INTERFACE NORM2
  MODULE PURE FUNCTION NRM2vector(obj) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj(:)
    !! array of vectors
    REAL(DFP) :: ans
    !! Euclidean norm
  END FUNCTION NRM2vector
END INTERFACE NORM2

!----------------------------------------------------------------------------
!                                                                Norm1@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Returns the l1 norm of a [[RealVector_]]
!
! This function returns the sum of the absolute values stored in `obj`.
!
! Returns:
!   ans : REAL(DFP) - l1 norm of `obj`
!
! Formula:
!   $$ ans = \sum_{i=1}^{n} |v_i| $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/NORM1_test_1.F90)
!
! See also: [[NORMi]], [[ASUM]]

INTERFACE NORM1
  MODULE FUNCTION obj_NORM1(obj) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! input vector
    REAL(DFP) :: ans
    !! l1 norm
  END FUNCTION obj_NORM1
END INTERFACE NORM1

!----------------------------------------------------------------------------
!                                                                Normi@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Returns the maximum norm of a [[RealVector_]]
!
! This function returns the largest absolute value stored in `obj`.
! This is the l-infinity norm.
!
! Returns:
!   ans : REAL(DFP) - maximum norm of `obj`
!
! Formula:
!   $$ ans = \max_{i} |v_i| $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/NORMi_test_1.F90)
!
! See also: [[NORM1]]

INTERFACE NORMi
  MODULE FUNCTION obj_NORMi(obj) RESULT(ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! input vector
    REAL(DFP) :: ans
    !! maximum norm
  END FUNCTION obj_NORMi
END INTERFACE NORMi

!----------------------------------------------------------------------------
!                                                                 SWAP@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Swaps the values of two [[RealVector_]] (`scalarSWAPscalar`)
!
! This routine exchanges the values stored in `X` and `Y`.
!
! @note
! `X` and `Y` must have the same size.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/SWAP_test_1.F90)
!
! See also: [[vectorSWAPvector]], [[scalarSWAPintrinsic]]

INTERFACE SWAP
  MODULE PURE SUBROUTINE scalarSWAPscalar(X, Y)
    CLASS(RealVector_), INTENT(INOUT) :: X
    !! first vector
    CLASS(RealVector_), INTENT(INOUT) :: Y
    !! second vector
  END SUBROUTINE scalarSWAPscalar

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Swaps two arrays of [[RealVector_]] (`vectorSWAPvector`)
!
! This routine swaps `X(i)` and `Y(i)` for each `i`.
! That is, it exchanges the values of the two vectors in each pair.
!
! @note
! `X` and `Y` must have the same length. `X(i)` and `Y(i)` must have
! the same size.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/SWAP_test_1.F90)
!
! See also: [[scalarSWAPscalar]]

  MODULE PURE SUBROUTINE vectorSWAPvector(X, Y)
    CLASS(RealVector_), INTENT(INOUT) :: X(:)
    !! first array of vectors
    CLASS(RealVector_), INTENT(INOUT) :: Y(:)
    !! second array of vectors
  END SUBROUTINE vectorSWAPvector

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Swaps a [[RealVector_]] and a real array (`scalarSWAPintrinsic`)
!
! This routine exchanges the values stored in `X` and the array `Y`.
!
! @note
! `Y` must have the same size as `X`.
! @endnote
!
! Examples
!
! - [test 1](|base|RealVector/examples/SWAP_test_1.F90)
!
! See also: [[scalarSWAPscalar]]

  MODULE PURE SUBROUTINE scalarSWAPintrinsic(X, Y)
    CLASS(RealVector_), INTENT(INOUT) :: X
    !! input vector
    REAL(DFP), INTENT(INOUT) :: Y(:)
    !! real array
  END SUBROUTINE scalarSWAPintrinsic
END INTERFACE SWAP

!----------------------------------------------------------------------------
!                                                                  SCAL@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Scales a [[RealVector_]], `X = A * X` (`SCALscalar`)
!
! This routine multiplies every value of `X` by `A`.
!
! Formula:
!   $$ X_i = A \, X_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/SCAL_test_1.F90)
!
! See also: [[SCALvector]]

INTERFACE SCAL
  MODULE PURE SUBROUTINE SCALscalar(X, A)
    CLASS(RealVector_), INTENT(INOUT) :: X
    !! vector to scale
    REAL(DFP), INTENT(IN) :: A
    !! scale factor
  END SUBROUTINE SCALscalar

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-25
! summary: Scales an array of [[RealVector_]], `X(i) = A * X(i)`
!
! This routine multiplies every value of every `X(i)` by `A`.
!
! Formula:
!   $$ X(i)_j = A \, X(i)_j $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/SCAL_test_1.F90)
!
! See also: [[SCALscalar]]

  MODULE PURE SUBROUTINE SCALvector(X, A)
    CLASS(RealVector_), INTENT(INOUT) :: X(:)
    !! array of vectors to scale
    REAL(DFP), INTENT(IN) :: A
    !! scale factor
  END SUBROUTINE SCALvector
END INTERFACE SCAL

!----------------------------------------------------------------------------
!                                                                 PMUL@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-28
! summary: Multiplies two [[RealVector_]] entry by entry, `obj = obj1 * obj2`
!
! This routine stores the entrywise product of `obj1` and `obj2` in
! `obj`.
!
! The size of `obj` is taken from `obj1`.
! If `obj` is not allocated, or its size differs, the routine
! allocates it again.
!
! @note
! `obj1` and `obj2` must have the same size.
! In debug mode, the routine stops with an error if they do not.
! @endnote
!
! Formula:
!   $$ obj_i = obj1_i \, obj2_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/PMUL_test_1.F90)
! - [test 2](|base|RealVector/examples/PMUL_test_2.F90)
!
! See also: [[PDIV]]

INTERFACE PMUL
  MODULE SUBROUTINE obj_PMUL1(obj, obj1, obj2)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! result vector
    CLASS(RealVector_), INTENT(IN) :: obj1
    !! first factor
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! second factor
  END SUBROUTINE obj_PMUL1
END INTERFACE PMUL

!----------------------------------------------------------------------------
!                                                                 PDIV@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-28
! summary: Divides two [[RealVector_]] entry by entry, `obj = obj1 / obj2`
!
! This routine stores the entrywise quotient of `obj1` and `obj2` in
! `obj`.
!
! If `check_divide_by_zero` is true, it skips the entries where `obj2`
! is zero. Those entries of `obj` keep their old values.
! By default, `check_divide_by_zero` is false and the routine does not
! check.
!
! The size of `obj` is taken from `obj1`.
! If `obj` is not allocated, or its size differs, the routine
! allocates it again and sets it to zero.
! Then the skipped entries are zero.
!
! @note
! `obj1` and `obj2` must have the same size.
! In debug mode, the routine stops with an error if they do not.
! @endnote
!
! Formula:
!   $$ obj_i = obj1_i / obj2_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/PDIV_test_1.F90)
! - [test 2](|base|RealVector/examples/PDIV_test_2.F90)
!
! See also: [[PMUL]], [[Reciprocal]]

INTERFACE PDIV
  MODULE SUBROUTINE obj_PDIV1(obj, obj1, obj2, check_divide_by_zero)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! result vector
    CLASS(RealVector_), INTENT(IN) :: obj1
    !! numerator
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! denominator
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: check_divide_by_zero
    !! if true, skip entries with a zero denominator, so they keep
    !! their old values; default is false
  END SUBROUTINE obj_PDIV1
END INTERFACE PDIV

!----------------------------------------------------------------------------
!                                                            Reciprocal@BLAS1
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-28
! summary: Takes the entrywise reciprocal of a [[RealVector_]],
! `obj1 = 1.0 / obj2`
!
! This routine stores the reciprocal of each entry of `obj2` in `obj1`.
!
! If `check_divide_by_zero` is true, it skips the entries where `obj2`
! is zero. Those entries of `obj1` keep their old values.
! By default, `check_divide_by_zero` is false and the routine does not
! check.
!
! The size of `obj1` is taken from `obj2`.
! If `obj1` is not allocated, or its size differs, the routine
! allocates it again and sets it to zero.
! Then the skipped entries are zero.
!
! Formula:
!   $$ obj1_i = 1 / obj2_i $$
!
! Examples
!
! - [test 1](|base|RealVector/examples/Reciprocal_test_1.F90)
! - [test 2](|base|RealVector/examples/Reciprocal_test_2.F90)
!
! See also: [[PDIV]]

INTERFACE Reciprocal
  MODULE SUBROUTINE obj_Reciprocal1(obj1, obj2, check_divide_by_zero)
    CLASS(RealVector_), INTENT(INOUT) :: obj1
    !! result vector
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! input vector
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: check_divide_by_zero
    !! if true, skip entries where `obj2` is zero, so they keep
    !! their old values; default is false
  END SUBROUTINE obj_Reciprocal1
END INTERFACE Reciprocal

END MODULE RealVector_Blas1Methods
