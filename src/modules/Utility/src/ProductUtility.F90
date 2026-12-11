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
! summary: Outer, Kronecker and vector products of arrays.
!
! This module contains these generic routines.
!
! - `OuterProd` returns the outer product of two, three or four arrays.
!   The result has rank 6 or less. Its shape is the shapes of the
!   operands, one after another.
! - `OuterProd_` updates a given array with the outer product. It does
!   not cover every rank combination of `OuterProd`.
! - `OTimesTilda` updates a given array with a Kronecker product. It
!   builds a space-time matrix from a time matrix and a space matrix.
!   `OTimesTilda_` is another name for it.
! - `VectorProduct` returns the cross product of two vectors of size 3.
!   `Vector_Product` and `Cross_Product` are other names for it.
!
! `OuterProd_` and `OTimesTilda` do not allocate. They write only the
! leading block of `ans`. They do not check that `ans` is large enough.
!
! If `anscoeff` is zero, `OuterProd_` and `OTimesTilda` do not use the old
! values of `ans`. The old values may then be `NaN` or `Inf`.
!
! Changes:
!   - 2026-12-12: With `anscoeff` zero, `NaN` and `Inf` in the old `ans` no
!     longer reach the result

MODULE ProductUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE
PUBLIC :: OuterProd
PUBLIC :: OuterProd_
PUBLIC :: OTimesTilda
PUBLIC :: OTimesTilda_
PUBLIC :: Cross_Product
PUBLIC :: Vector_Product
PUBLIC :: VectorProduct

!----------------------------------------------------------------------------
!                                                                OTimesTilda
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-13
! summary: Kronecker (space-time) product of two matrices
!
! Adds the Kronecker product of a time matrix and a space matrix to `ans`.
! The time matrix is `a`. The space matrix is `b`.
!
! The update is `ans = anscoeff * ans + scale * kron(a, b)`. The result
! is a space-time matrix in DOF format. Its block `(i, j)` is
! `a(i, j) * b`.
!
! The routine writes only `ans(1:nrow, 1:ncol)`, with
! `nrow = SIZE(a, 1) * SIZE(b, 1)` and `ncol = SIZE(a, 2) * SIZE(b, 2)`.
! Other entries of `ans` do not change.
!
! `OTimesTilda_` is another name for this routine.
!
! @warning
! `ans` must have at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Changes:
!   - 2026-12-12: `anscoeff` and `scale` now come before `ans`
!
! Formula:
!   $$\mathrm{ans}_{(i-1)n+p,\,(j-1)m+q} \leftarrow
!     \alpha\, \mathrm{ans}_{(i-1)n+p,\,(j-1)m+q} + \beta\, a_{ij}\, b_{pq}$$
!   where $n$ = `SIZE(b, 1)`, $m$ = `SIZE(b, 2)`, $\alpha$ is `anscoeff`
!   and $\beta$ is `scale`.
!
! Examples
!
! - [test 1](|base|Utility/examples/OTimesTilda_test_1.F90)
! - [test 4](|base|Utility/examples/OTimesTilda_test_4.F90)
!   with positional arguments
! - [test 5](|base|Utility/examples/OTimesTilda_test_5.F90)
!   with `anscoeff` zero

INTERFACE OTimesTilda
  MODULE PURE SUBROUTINE OTimesTilda1(a, b, anscoeff, scale, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! time matrix
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! space matrix
    REAL(DFP), INTENT(IN) :: anscoeff
    !! coefficient of the old `ans`
    !! if zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! coefficient of `kron(a, b)`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space-time matrix in DOF format, updated in place
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE OTimesTilda1
END INTERFACE OTimesTilda

INTERFACE OTimesTilda_
  MODULE PROCEDURE OTimesTilda1
END INTERFACE OTimesTilda_

!----------------------------------------------------------------------------
!                                                                OtimesTilda
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-13
! summary: Kronecker (space-time) product of two vectors
!
! Adds the Kronecker product of a time vector and a space vector to `ans`.
! The time vector is `a`. The space vector is `b`.
!
! The update is `ans = anscoeff * ans + scale * kron(a, b)`. It writes
! only `ans(1:tsize)`, with `tsize = SIZE(a) * SIZE(b)`. Other entries of
! `ans` do not change.
!
! `OTimesTilda_` is another name for this routine.
!
! @warning
! `ans` must have at least `tsize` entries. The routine does not check
! this.
! @endwarning
!
! Changes:
!   - 2026-12-12: `anscoeff` and `scale` now come before `ans`
!
! Formula:
!   $$\mathrm{ans}_{(i-1)n+j} \leftarrow
!     \alpha\, \mathrm{ans}_{(i-1)n+j} + \beta\, a_i\, b_j$$
!   where $n$ = `SIZE(b)`, $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 2](|base|Utility/examples/OTimesTilda_test_2.F90)
!
! See also: [[OTimesTilda1]]

INTERFACE OTimesTilda
  MODULE PURE SUBROUTINE OTimesTilda2(a, b, anscoeff, scale, ans, tsize)
    REAL(DFP), INTENT(IN) :: a(:)
    !! time vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! space vector
    REAL(DFP), INTENT(IN) :: anscoeff
    !! coefficient of the old `ans`
    !! if zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! coefficient of the product
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! space-time vector, updated in place
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`
  END SUBROUTINE OTimesTilda2
END INTERFACE OTimesTilda

INTERFACE OTimesTilda_
  MODULE PROCEDURE OTimesTilda2
END INTERFACE OTimesTilda_

!----------------------------------------------------------------------------
!                                                                OTimesTilda
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-08-13
! summary: Kronecker (space-time) product of four vectors
!
! Adds the Kronecker product of two outer products to `ans`.
! The time matrix is `OuterProd(a, b)`. The space matrix is
! `OuterProd(c, d)`. The routine does not form these matrices.
!
! The update is `ans = anscoeff * ans + scale * kron(OuterProd(a, b),
! OuterProd(c, d))`. It writes only `ans(1:nrow, 1:ncol)`, with
! `nrow = SIZE(a) * SIZE(c)` and `ncol = SIZE(b) * SIZE(d)`. Other entries
! of `ans` do not change.
!
! `OTimesTilda_` is another name for this routine.
!
! @warning
! `ans` must have at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Changes:
!   - 2026-12-12: `anscoeff` and `scale` now come before `ans`
!
! Formula:
!   $$\mathrm{ans}_{(i-1)n+p,\,(j-1)m+q} \leftarrow
!     \alpha\, \mathrm{ans}_{(i-1)n+p,\,(j-1)m+q}
!     + \beta\, a_i\, b_j\, c_p\, d_q$$
!   where $n$ = `SIZE(c)`, $m$ = `SIZE(d)`, $\alpha$ is `anscoeff` and
!   $\beta$ is `scale`.
!
! Examples
!
! - [test 3](|base|Utility/examples/OTimesTilda_test_3.F90)
!
! See also: [[OTimesTilda1]]

INTERFACE OTimesTilda
  MODULE PURE SUBROUTINE OTimesTilda3( &
    a, b, c, d, anscoeff, scale, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a(:), b(:)
    !! vectors of the time matrix `OuterProd(a, b)`
    REAL(DFP), INTENT(IN) :: c(:), d(:)
    !! vectors of the space matrix `OuterProd(c, d)`
    REAL(DFP), INTENT(IN) :: anscoeff
    !! coefficient of the old `ans`
    !! if zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! coefficient of the product
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! space-time matrix in DOF format, updated in place
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE OTimesTilda3
END INTERFACE OTimesTilda

INTERFACE OTimesTilda_
  MODULE PROCEDURE OTimesTilda3
END INTERFACE OTimesTilda_

!----------------------------------------------------------------------------
!                                                             Vector_Product
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-09
! summary: Vector (cross) product of two vectors of size 3
!
! Returns the cross product `c = a x b` of two vectors of size 3.
! It works for `REAL32` and `REAL64`. The result has the kind of `a` and
! `b`.
!
! `Vector_Product`, `VectorProduct` and `Cross_Product` are three names
! for the same function.
!
! Returns:
!   c : REAL, rank(1) - `a x b`, `SIZE(c) = 3`, same kind as `a`
!
! Formula:
!   $$\mathbf{c} = \mathbf{a} \times \mathbf{b} =
!     \begin{bmatrix} a_2 b_3 - a_3 b_2 \\ a_3 b_1 - a_1 b_3 \\
!     a_1 b_2 - a_2 b_1 \end{bmatrix}$$
!
! Examples
!
! - [test 1](|base|Utility/examples/VectorProduct_test_1.F90)

INTERFACE Vector_Product
  MODULE PURE FUNCTION vectorProduct_1(a, b) RESULT(c)
    REAL(REAL64), INTENT(IN) :: a(3), b(3)
    !! first and second vector of size 3
    REAL(REAL64) :: c(3)
    !! cross product `a x b`
  END FUNCTION vectorProduct_1

  MODULE PURE FUNCTION vectorProduct_2(a, b) RESULT(c)
    REAL(REAL32), INTENT(IN) :: a(3), b(3)
    !! first and second vector of size 3
    REAL(REAL32) :: c(3)
    !! cross product `a x b`
  END FUNCTION vectorProduct_2
END INTERFACE Vector_Product

INTERFACE Cross_Product
  MODULE PROCEDURE vectorProduct_1, vectorProduct_2
END INTERFACE Cross_Product

INTERFACE VectorProduct
  MODULE PROCEDURE vectorProduct_1, vectorProduct_2
END INTERFACE VectorProduct

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-09
! summary: Outer product of rank-1 and rank-1 arrays
!
! Returns the outer (tensor) product of two vectors as a matrix.
! The result has shape `[SIZE(a), SIZE(b)]`.
!
! Returns:
!   ans : REAL(DFP), rank(2) - outer product, `SHAPE(ans) = [SIZE(a),
!     SIZE(b)]`
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2} =
!     a_{i_1}\, b_{i_2}$$
!
! Examples
!
! - [test 1](|base|Utility/examples/OuterProd_test_1.F90)
!
! See also: [[OuterProd_r1r1_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:), b(:)
    !! first and second vector
    REAL(DFP) :: ans(SIZE(a), SIZE(b))
    !! outer product
  END FUNCTION OuterProd_r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                 OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-09
! summary: Outer product of rank-1 and rank-1 arrays, no allocation
!
! Adds the outer product of `a` and `b` to `ans` without allocation.
!
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b)`.
! It writes only `ans(1:nrow, 1:ncol)`, with `nrow = SIZE(a)` and
! `ncol = SIZE(b)`. Other entries of `ans` do not change.
!
! @warning
! `ans` must have at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2} \leftarrow
!     \alpha\, \mathrm{ans}_{i_1 i_2}
!     + \beta\, a_{i_1}\, b_{i_2}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 1](|base|Utility/examples/OuterProd__test_1.F90)
! - [test 12](|base|Utility/examples/OuterProd__test_12.F90)
!   with `anscoeff` zero
!
! See also: [[OuterProd_r1r1]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r1r1_( &
    a, b, anscoeff, scale, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a(:), b(:)
    !! first and second vector, their sizes give `nrow` and `ncol`
    REAL(DFP), INTENT(IN) :: anscoeff
    !! coefficient of the old `ans`
    !! if zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! coefficient of the outer product
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated in place, only `ans(1:nrow, 1:ncol)` changes
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE OuterProd_r1r1_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                 OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-09
! summary: Outer product of the leading parts of two vectors, no allocation
!
! Adds the outer product of `a(1:sizeA)` and `b(1:sizeB)` to `ans`.
! Use it when `a` and `b` are work arrays larger than the data they hold.
!
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b)`, on the
! first `sizeA` entries of `a` and the first `sizeB` entries of `b`. It
! writes only `ans(1:nrow, 1:ncol)`, with `nrow = sizeA` and
! `ncol = sizeB`. Other entries of `ans` do not change.
!
! @warning
! `ans` must have at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Formula:
!   $$\mathrm{ans}_{ij} \leftarrow \alpha\, \mathrm{ans}_{ij}
!     + \beta\, a_i\, b_j,
!     \quad i = 1, \dots, \mathrm{sizeA},\;
!     j = 1, \dots, \mathrm{sizeB}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 2](|base|Utility/examples/OuterProd__test_2.F90)
!
! See also: [[OuterProd_r1r1_]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE SafeOuterProd_r1r1_( &
    a, b, sizeA, sizeB, anscoeff, scale, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a(:), b(:)
    !! first and second vector, `SIZE(a) >= sizeA` and `SIZE(b) >= sizeB`
    INTEGER(I4B), INTENT(IN) :: sizeA, sizeB
    !! number of entries of `a` and `b` to use
    REAL(DFP), INTENT(IN) :: anscoeff
    !! coefficient of the old `ans`
    !! if zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! coefficient of the outer product
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated in place, only `ans(1:nrow, 1:ncol)` changes
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE SafeOuterProd_r1r1_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                 OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-09
! summary: Outer product of two matrix columns without allocation
!
! Adds the outer product of two matrix columns to `ans`.
! The columns are `a(1:rowA, iColA)` and `b(1:rowB, iColB)`.
! This avoids copying the columns into temporary vectors.
!
! The update is `ans = anscoeff * ans + scale * OuterProd(x, y)`, where
! `x` and `y` are the two columns. It writes only `ans(1:nrow, 1:ncol)`,
! with `nrow = rowA` and `ncol = rowB`. Other entries of `ans` do not
! change.
!
! @warning
! `ans` must have at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Formula:
!   $$\mathrm{ans}_{ij} \leftarrow \alpha\, \mathrm{ans}_{ij}
!     + \beta\, a_{i,c_a}\, b_{j,c_b}$$
!   where $c_a$ is `iColA`, $c_b$ is `iColB`, $\alpha$ is `anscoeff` and
!   $\beta$ is `scale`.
!
! Examples
!
! - [test 3](|base|Utility/examples/OuterProd__test_3.F90)
!
! See also: [[OuterProd_r1r1_]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE SafeOuterProd_r1r1b_( &
    a, b, rowA, rowB, iColA, iColB, anscoeff, scale, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
    !! matrices that hold the two columns, `SIZE(a, 1) >= rowA` and
    !! `SIZE(b, 1) >= rowB`
    INTEGER(I4B), INTENT(IN) :: rowA, rowB, iColA, iColB
    !! Use `rowA` rows of `a` and `rowB` rows of `b`.
    !! The columns are `iColA` in `a` and `iColB` in `b`.
    REAL(DFP), INTENT(IN) :: anscoeff
    !! coefficient of the old `ans`
    !! if zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! coefficient of the outer product
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated in place, only `ans(1:nrow, 1:ncol)` changes
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE SafeOuterProd_r1r1b_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-09
! summary: Outer product of two vectors, or its symmetric part
!
! Returns the outer product of `a` and `b` as a matrix.
! The result has shape `[SIZE(a), SIZE(b)]`.
!
! If `sym` is false, the result equals `OuterProd(a, b)`.
! If `sym` is true, the result is the symmetric part
! `(a x b + b x a) / 2`.
!
! @warning
! If `sym` is true, `SIZE(a)` must equal `SIZE(b)`. The function does not
! check this. Vectors of different sizes give wrong results or a crash.
! @endwarning
!
! Returns:
!   ans : REAL(DFP), rank(2) - outer product, `SHAPE(ans) = [SIZE(a),
!     SIZE(b)]`
!
! Formula:
!   $$\mathrm{ans}_{ij} = \begin{cases}
!     a_i\, b_j, & \text{if sym is false} \\
!     \frac{1}{2}\left(a_i\, b_j + b_i\, a_j\right), & \text{if sym is true}
!   \end{cases}$$
!
! Examples
!
! - [test 2](|base|Utility/examples/OuterProd_test_2.F90)
!
! See also: [[OuterProd_r1r1s_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1s(a, b, sym) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:), b(:)
    !! first and second vector
    REAL(DFP), DIMENSION(SIZE(a), SIZE(b)) :: ans
    !! outer product, or its symmetric part
    LOGICAL(LGT), INTENT(IN) :: sym
    !! if true, return the symmetric part of the product
  END FUNCTION OuterProd_r1r1s
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                 OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-03-09
! summary: Symmetric or plain outer product of two vectors, no allocation
!
! Adds the outer product of `a` and `b` to `ans`.
! If `sym` is true, it adds the symmetric part of the product instead.
!
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b, sym)`.
! It writes only `ans(1:nrow, 1:ncol)`, with `nrow = SIZE(a)` and
! `ncol = SIZE(b)`. Other entries of `ans` do not change.
!
! @warning
! `ans` must have at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! @warning
! If `sym` is true, `SIZE(a)` must equal `SIZE(b)`. The routine does not
! check this and reads out of bounds otherwise.
! @endwarning
!
! Formula:
!   $$\mathrm{ans}_{ij} \leftarrow \alpha\, \mathrm{ans}_{ij} + \begin{cases}
!     \beta\, a_i\, b_j, & \text{if sym is false} \\
!     \frac{\beta}{2}\left(a_i\, b_j + b_i\, a_j\right),
!     & \text{if sym is true}
!   \end{cases}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 4](|base|Utility/examples/OuterProd__test_4.F90)
!
! See also: [[OuterProd_r1r1s]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r1r1s_( &
    a, b, sym, anscoeff, scale, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: a(:), b(:)
    !! first and second vector
    LOGICAL(LGT), INTENT(IN) :: sym
    !! if true, use the symmetric part of the product
    REAL(DFP), INTENT(IN) :: anscoeff
    !! coefficient of the old `ans`
    !! if zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! coefficient of the product
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! updated in place, only `ans(1:nrow, 1:ncol)` changes
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE OuterProd_r1r1s_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1 and rank-2 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 3.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3} =
!     a_{i_1}\, b_{i_2 i_3}$$
!
! Examples
!
! - [test 3](|base|Utility/examples/OuterProd_test_3.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r2(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP) :: ans(SIZE(a), SIZE(b, 1), SIZE(b, 2))
    !! outer product of `a` and `b`, a rank-3 array
  END FUNCTION OuterProd_r1r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-03-05
! summary: Outer product of rank-1 and rank-2 arrays, no allocation
!
! Updates `ans` with the outer product of `a` and `b`.
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b)`.
! It does not allocate memory.
!
! Only the leading block `ans(1:dim1, 1:dim2, 1:dim3)` changes.
! The other entries of `ans` stay as they are.
!
! @note
! `ans` must be at least as large as the result in every dimension.
! The routine does not check this.
! @endnote
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3} \leftarrow
!     \alpha\, \mathrm{ans}_{i_1 i_2 i_3}
!     + \beta\, a_{i_1}\, b_{i_2 i_3}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 5](|base|Utility/examples/OuterProd__test_5.F90)
!
! See also: [[OuterProd]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r1r2_(a, b, anscoeff, scale, ans, &
                                         dim1, dim2, dim3)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: anscoeff
    !! multiplies the old value of `ans`
    !! if it is zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! multiplies the outer product
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! rank-3 array, updated in place
    !! `SIZE(ans, k)` is at least the k-th extent of the result
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extents written in `ans`
    !! `dim1 = SIZE(a)`, `dim2 = SIZE(b, 1)`, `dim3 = SIZE(b, 2)`
  END SUBROUTINE OuterProd_r1r2_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1 and rank-3 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 4.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} =
!     a_{i_1}\, b_{i_2 i_3 i_4}$$
!
! Examples
!
! - [test 4](|base|Utility/examples/OuterProd_test_4.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r3(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :, :)
    !! second operand, a rank-3 array
    REAL(DFP) :: ans(SIZE(a), SIZE(b, 1), SIZE(b, 2), SIZE(b, 3))
    !! outer product of `a` and `b`, a rank-4 array
  END FUNCTION OuterProd_r1r3
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1 and rank-4 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1}\, b_{i_2 i_3 i_4 i_5}$$
!
! Examples
!
! - [test 5](|base|Utility/examples/OuterProd_test_5.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r4(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :, :, :)
    !! second operand, a rank-4 array
    REAL(DFP) :: ans(SIZE(a), SIZE(b, 1), SIZE(b, 2), SIZE(b, 3), SIZE(b, 4))
    !! outer product of `a` and `b`, a rank-5 array
  END FUNCTION OuterProd_r1r4
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1 and rank-5 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1}\, b_{i_2 i_3 i_4 i_5 i_6}$$
!
! Examples
!
! - [test 6](|base|Utility/examples/OuterProd_test_6.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r5(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :, :, :, :)
    !! second operand, a rank-5 array
    REAL(DFP) :: ans(SIZE(a), SIZE(b, 1), SIZE(b, 2), SIZE(b, 3), &
                     SIZE(b, 4), SIZE(b, 5))
    !! outer product of `a` and `b`, a rank-6 array
  END FUNCTION OuterProd_r1r5
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Outer product of rank-2 and rank-1 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 3.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3} =
!     a_{i_1 i_2}\, b_{i_3}$$
!
! Examples
!
! - [test 7](|base|Utility/examples/OuterProd_test_7.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r1(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b))
    !! outer product of `a` and `b`, a rank-3 array
  END FUNCTION OuterProd_r2r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                 OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-09-04
! summary: Outer product of rank-2 and rank-1 arrays, no allocation
!
! Updates `ans` with the outer product of `a` and `b`.
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b)`.
! It does not allocate memory.
!
! Only the leading block `ans(1:dim1, 1:dim2, 1:dim3)` changes.
! The other entries of `ans` stay as they are.
!
! @note
! `ans` must be at least as large as the result in every dimension.
! The routine does not check this.
! @endnote
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3} \leftarrow
!     \alpha\, \mathrm{ans}_{i_1 i_2 i_3}
!     + \beta\, a_{i_1 i_2}\, b_{i_3}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 6](|base|Utility/examples/OuterProd__test_6.F90)
!
! See also: [[OuterProd]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r2r1_( &
    a, b, anscoeff, scale, ans, dim1, dim2, dim3)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: anscoeff
    !! multiplies the old value of `ans`
    !! if it is zero, the old values of `ans` are not used
    REAL(DFP), INTENT(IN) :: scale
    !! multiplies the outer product
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! rank-3 array, updated in place
    !! `SIZE(ans, k)` is at least the k-th extent of the result
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extents written in `ans`
    !! `dim1 = SIZE(a, 1)`, `dim2 = SIZE(a, 2)`, `dim3 = SIZE(b)`
  END SUBROUTINE OuterProd_r2r1_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2 and rank-2 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 4.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} =
!     a_{i_1 i_2}\, b_{i_3 i_4}$$
!
! Examples
!
! - [test 8](|base|Utility/examples/OuterProd_test_8.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r2(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(b, 2))
    !! outer product of `a` and `b`, a rank-4 array
  END FUNCTION OuterProd_r2r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2 and rank-2 arrays, no allocation
!
! Updates `ans` with the outer product of `a` and `b`.
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b)`.
! It does not allocate memory.
!
! Only the leading block `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)` changes.
! The other entries of `ans` stay as they are.
!
! @note
! `ans` must be at least as large as the result in every dimension.
! The routine does not check this.
! @endnote
!
! Changes:
!   - 2026-12-12: `anscoeff` and `scale` now come before `ans`
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} \leftarrow
!     \alpha\, \mathrm{ans}_{i_1 i_2 i_3 i_4}
!     + \beta\, a_{i_1 i_2}\, b_{i_3 i_4}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 7](|base|Utility/examples/OuterProd__test_7.F90)
! - [test 11](|base|Utility/examples/OuterProd__test_11.F90)
!   with positional arguments
! - [test 51](|base|Utility/examples/OuterProd_test_51.F90)
!   sizes when `b` has no columns
!
! See also: [[OuterProd]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r2r2_( &
    a, b, anscoeff, scale, ans, dim1, dim2, dim3, dim4)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: anscoeff, scale
    !! `anscoeff` multiplies the old value of `ans`
    !! if it is zero, the old values of `ans` are not used
    !! `scale` multiplies the outer product
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! rank-4 array, updated in place
    !! `SIZE(ans, k)` is at least the k-th extent of the result
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! extents written in `ans`
    !! `dim1 = SIZE(a, 1)`, `dim2 = SIZE(a, 2)`
    !! `dim3 = SIZE(b, 1)`, `dim4 = SIZE(b, 2)`
  END SUBROUTINE OuterProd_r2r2_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2 and rank-3 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1 i_2}\, b_{i_3 i_4 i_5}$$
!
! Examples
!
! - [test 9](|base|Utility/examples/OuterProd_test_9.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r3(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:, :, :)
    !! second operand, a rank-3 array
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(b, 2), &
                     SIZE(b, 3))
    !! outer product of `a` and `b`, a rank-5 array
  END FUNCTION OuterProd_r2r3
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2 and rank-4 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2}\, b_{i_3 i_4 i_5 i_6}$$
!
! Examples
!
! - [test 10](|base|Utility/examples/OuterProd_test_10.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r4(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:, :, :, :)
    !! second operand, a rank-4 array
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(b, 2), &
                     SIZE(b, 3), SIZE(b, 4))
    !! outer product of `a` and `b`, a rank-6 array
  END FUNCTION OuterProd_r2r4
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-3 and rank-1 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 4.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the index of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} =
!     a_{i_1 i_2 i_3}\, b_{i_4}$$
!
! Examples
!
! - [test 11](|base|Utility/examples/OuterProd_test_11.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r3r1(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :)
    !! first operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(b))
    !! outer product of `a` and `b`, a rank-4 array
  END FUNCTION OuterProd_r3r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-3 and rank-2 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1 i_2 i_3}\, b_{i_4 i_5}$$
!
! Examples
!
! - [test 12](|base|Utility/examples/OuterProd_test_12.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r3r2(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :)
    !! first operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(b, 1), &
                     SIZE(b, 2))
    !! outer product of `a` and `b`, a rank-5 array
  END FUNCTION OuterProd_r3r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-3 and rank-3 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2 i_3}\, b_{i_4 i_5 i_6}$$
!
! Examples
!
! - [test 13](|base|Utility/examples/OuterProd_test_13.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r3r3(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :)
    !! first operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: b(:, :, :)
    !! second operand, a rank-3 array
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(b, 1), &
                     SIZE(b, 2), SIZE(b, 3))
    !! outer product of `a` and `b`, a rank-6 array
  END FUNCTION OuterProd_r3r3
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-4 and rank-1 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the index of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1 i_2 i_3 i_4}\, b_{i_5}$$
!
! Examples
!
! - [test 14](|base|Utility/examples/OuterProd_test_14.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r4r1(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :, :)
    !! first operand, a rank-4 array
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(a, 4), &
                     SIZE(b, 1))
    !! outer product of `a` and `b`, a rank-5 array
  END FUNCTION OuterProd_r4r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-4 and rank-2 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the indices of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2 i_3 i_4}\, b_{i_5 i_6}$$
!
! Examples
!
! - [test 15](|base|Utility/examples/OuterProd_test_15.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r4r2(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :, :)
    !! first operand, a rank-4 array
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(a, 4), &
                     SIZE(b, 1), SIZE(b, 2))
    !! outer product of `a` and `b`, a rank-6 array
  END FUNCTION OuterProd_r4r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-5 and rank-1 arrays
!
! Returns the outer product of `a` and `b`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b)]`.
! The indices of `a` come first, then the index of `b`.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2 i_3 i_4 i_5}\, b_{i_6}$$
!
! Examples
!
! - [test 16](|base|Utility/examples/OuterProd_test_16.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r5r1(a, b) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :, :, :)
    !! first operand, a rank-5 array
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(a, 4), &
                     SIZE(a, 5), SIZE(b, 1))
    !! outer product of `a` and `b`, a rank-6 array
  END FUNCTION OuterProd_r5r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 3.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3} =
!     a_{i_1}\, b_{i_2}\, c_{i_3}$$
!
! Examples
!
! - [test 17](|base|Utility/examples/OuterProd_test_17.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-3 array
  END FUNCTION OuterProd_r1r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1 and rank-1 arrays, no allocation
!
! Updates `ans` with the outer product of `a`, `b` and `c`.
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b, c)`.
!
! Only the leading block `ans(1:dim1, 1:dim2, 1:dim3)` changes.
! The other entries of `ans` stay as they are.
!
! @note
! `ans` must be at least as large as the result.
! This is not checked.
! @endnote
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3} \leftarrow
!     \alpha\, \mathrm{ans}_{i_1 i_2 i_3}
!     + \beta\, a_{i_1}\, b_{i_2}\, c_{i_3}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 8](|base|Utility/examples/OuterProd__test_8.F90)
!
! See also: [[OuterProd]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r1r1r1_( &
    a, b, c, anscoeff, scale, ans, dim1, dim2, dim3)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! array to update, with `SIZE(ans, k)` at least `dimk`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extents written in `ans`: `SIZE(a)`, `SIZE(b)` and `SIZE(c)`
    REAL(DFP), INTENT(IN) :: anscoeff, scale
    !! `anscoeff` multiplies the old `ans`; `scale` multiplies the product
    !! if `anscoeff` is zero, the old values of `ans` are not used
  END SUBROUTINE OuterProd_r1r1r1_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1 and rank-2 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 4.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} =
!     a_{i_1}\, b_{i_2}\, c_{i_3 i_4}$$
!
! Examples
!
! - [test 18](|base|Utility/examples/OuterProd_test_18.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r2(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(c, 2))
    !! outer product of `a`, `b` and `c`, a rank-4 array
  END FUNCTION OuterProd_r1r1r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                 OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1 and rank-2 arrays, no allocation
!
! Updates `ans` with the outer product of `a`, `b` and `c`.
! The update is `ans = anscoeff * ans + scale * OuterProd(a, b, c)`.
!
! Only the leading block `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)` changes.
! The other entries of `ans` stay as they are.
!
! @note
! `ans` must be at least as large as the result.
! This is not checked.
! @endnote
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} \leftarrow
!     \alpha\, \mathrm{ans}_{i_1 i_2 i_3 i_4}
!     + \beta\, a_{i_1}\, b_{i_2}\, c_{i_3 i_4}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 9](|base|Utility/examples/OuterProd__test_9.F90)
! - [test 51](|base|Utility/examples/OuterProd_test_51.F90)
!   sizes when `c` has no columns
!
! See also: [[OuterProd]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r1r1r2_( &
    a, b, c, anscoeff, scale, ans, dim1, dim2, dim3, dim4)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand, a matrix
    REAL(DFP), INTENT(IN) :: anscoeff, scale
    !! `anscoeff` multiplies the old `ans`; `scale` multiplies the product
    !! if `anscoeff` is zero, the old values of `ans` are not used
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! array to update, with `SIZE(ans, k)` at least `dimk`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! extents written in `ans`: `SIZE(a)`, `SIZE(b)`, `SIZE(c, 1)` and
    !! `SIZE(c, 2)`
  END SUBROUTINE OuterProd_r1r1r2_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1 and rank-3 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1}\, b_{i_2}\, c_{i_3 i_4 i_5}$$
!
! Examples
!
! - [test 19](|base|Utility/examples/OuterProd_test_19.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r3(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:, :, :)
    !! third operand, a rank-3 array
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(c, 2), &
                     SIZE(c, 3))
    !! outer product of `a`, `b` and `c`, a rank-5 array
  END FUNCTION OuterProd_r1r1r3
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1 and rank-4 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1}\, b_{i_2}\, c_{i_3 i_4 i_5 i_6}$$
!
! Examples
!
! - [test 20](|base|Utility/examples/OuterProd_test_20.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r4(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:, :, :, :)
    !! third operand, a rank-4 array
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(c, 2), &
                     SIZE(c, 3), SIZE(c, 4))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r1r1r4
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-2 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 4.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} =
!     a_{i_1}\, b_{i_2 i_3}\, c_{i_4}$$
!
! Examples
!
! - [test 21](|base|Utility/examples/OuterProd_test_21.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r2r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-4 array
  END FUNCTION OuterProd_r1r2r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-2 and rank-2 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1}\, b_{i_2 i_3}\, c_{i_4 i_5}$$
!
! Examples
!
! - [test 22](|base|Utility/examples/OuterProd_test_22.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r2r2(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(c, 1), &
                     SIZE(c, 2))
    !! outer product of `a`, `b` and `c`, a rank-5 array
  END FUNCTION OuterProd_r1r2r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-2 and rank-3 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1}\, b_{i_2 i_3}\, c_{i_4 i_5 i_6}$$
!
! Examples
!
! - [test 23](|base|Utility/examples/OuterProd_test_23.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r2r3(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: c(:, :, :)
    !! third operand, a rank-3 array
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(c, 1), &
                     SIZE(c, 2), SIZE(c, 3))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r1r2r3
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-3 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1}\, b_{i_2 i_3 i_4}\, c_{i_5}$$
!
! Examples
!
! - [test 24](|base|Utility/examples/OuterProd_test_24.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r3r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :, :)
    !! second operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(b, 3), &
                     SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-5 array
  END FUNCTION OuterProd_r1r3r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-3 and rank-2 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1}\, b_{i_2 i_3 i_4}\, c_{i_5 i_6}$$
!
! Examples
!
! - [test 25](|base|Utility/examples/OuterProd_test_25.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r3r2(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :, :)
    !! second operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(b, 3), &
                     SIZE(c, 1), SIZE(c, 2))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r1r3r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-4 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1}\, b_{i_2 i_3 i_4 i_5}\, c_{i_6}$$
!
! Examples
!
! - [test 26](|base|Utility/examples/OuterProd_test_26.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r4r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:, :, :, :)
    !! second operand, a rank-4 array
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(b, 3), &
                     SIZE(b, 4), SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r1r4r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 4.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} =
!     a_{i_1 i_2}\, b_{i_3}\, c_{i_4}$$
!
! Examples
!
! - [test 27](|base|Utility/examples/OuterProd_test_27.F90)
!
! See also: [[OuterProd_]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r1r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-4 array
  END FUNCTION OuterProd_r2r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-1 and rank-1 arrays, no allocation
!
! Updates `ans` with the outer product of `a`, `b` and `c`.
! The new value is `anscoeff * ans + scale * OuterProd(a, b, c)`.
! It does not allocate memory.
!
! The routine writes only the leading block
! `ans(1:dim1, 1:dim2, 1:dim3, 1:dim4)`.
! Other entries of `ans` stay unchanged.
!
! @note
! `ans` must be at least as large as the result in every dimension.
! The routine does not check this.
! @endnote
!
! Changes:
!   - 2026-12-12: The arguments `anscoeff` and `scale`, in this order,
!     now come before `ans`
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} \leftarrow
!     \alpha\, \mathrm{ans}_{i_1 i_2 i_3 i_4}
!     + \beta\, a_{i_1 i_2}\, b_{i_3}\, c_{i_4}$$
!   where $\alpha$ is `anscoeff` and $\beta$ is `scale`.
!
! Examples
!
! - [test 10](|base|Utility/examples/OuterProd__test_10.F90)
! - [test 11](|base|Utility/examples/OuterProd__test_11.F90)
!   with positional arguments
!
! See also: [[OuterProd]]

INTERFACE OuterProd_
  MODULE PURE SUBROUTINE OuterProd_r2r1r1_( &
    a, b, c, anscoeff, scale, ans, dim1, dim2, dim3, dim4)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP), INTENT(IN) :: anscoeff, scale
    !! `anscoeff` multiplies the old value of `ans`
    !! if it is zero, the old values of `ans` are not used
    !! `scale` multiplies the outer product
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :, :)
    !! updated in place, `SIZE(ans, k)` is at least `dimk`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3, dim4
    !! extents written in `ans`
    !! `dim1 = SIZE(a, 1)`, `dim2 = SIZE(a, 2)`
    !! `dim3 = SIZE(b)`, `dim4 = SIZE(c)`
  END SUBROUTINE OuterProd_r2r1r1_
END INTERFACE OuterProd_

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-1 and rank-2 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1 i_2}\, b_{i_3}\, c_{i_4 i_5}$$
!
! Examples
!
! - [test 28](|base|Utility/examples/OuterProd_test_28.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r1r2(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(c, 1), &
                     SIZE(c, 2))
    !! outer product of `a`, `b` and `c`, a rank-5 array
  END FUNCTION OuterProd_r2r1r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-1 and rank-3 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2}\, b_{i_3}\, c_{i_4 i_5 i_6}$$
!
! Examples
!
! - [test 29](|base|Utility/examples/OuterProd_test_29.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r1r3(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:, :, :)
    !! third operand, a rank-3 array
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(c, 1), &
                     SIZE(c, 2), SIZE(c, 3))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r2r1r3
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-2 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1 i_2}\, b_{i_3 i_4}\, c_{i_5}$$
!
! Examples
!
! - [test 30](|base|Utility/examples/OuterProd_test_30.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r2r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(b, 2), &
                     SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-5 array
  END FUNCTION OuterProd_r2r2r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-2 and rank-2 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2}\, b_{i_3 i_4}\, c_{i_5 i_6}$$
!
! Examples
!
! - [test 31](|base|Utility/examples/OuterProd_test_31.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r2r2(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand, a matrix
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(b, 2), &
                     SIZE(c, 1), SIZE(c, 2))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r2r2r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-3, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 5.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5} =
!     a_{i_1 i_2 i_3}\, b_{i_4}\, c_{i_5}$$
!
! Examples
!
! - [test 32](|base|Utility/examples/OuterProd_test_32.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r3r1r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :)
    !! first operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(b, 1), &
                     SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-5 array
  END FUNCTION OuterProd_r3r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-3, rank-1 and rank-2 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2 i_3}\, b_{i_4}\, c_{i_5 i_6}$$
!
! Examples
!
! - [test 33](|base|Utility/examples/OuterProd_test_33.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r3r1r2(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :)
    !! first operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand, a matrix
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(b, 1), &
                     SIZE(c, 1), SIZE(c, 2))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r3r1r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-3, rank-2 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2 i_3}\, b_{i_4 i_5}\, c_{i_6}$$
!
! Examples
!
! - [test 34](|base|Utility/examples/OuterProd_test_34.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r3r2r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :)
    !! first operand, a rank-3 array
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand, a matrix
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(b, 1), &
                     SIZE(b, 2), SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r3r2r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-4, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b` and `c`.
! The result has rank 6.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2 i_3 i_4}\, b_{i_5}\, c_{i_6}$$
!
! Examples
!
! - [test 35](|base|Utility/examples/OuterProd_test_35.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r4r1r1(a, b, c) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :, :)
    !! first operand, a rank-4 array
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(a, 4), &
                     SIZE(b, 1), SIZE(c, 1))
    !! outer product of `a`, `b` and `c`, a rank-6 array
  END FUNCTION OuterProd_r4r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 4.
! Its shape is `[SHAPE(a), SHAPE(b), SHAPE(c), SHAPE(d)]`.
! The indices of the operands follow one after another.
!
! Formula:
!   $$\mathrm{ans}_{i_1 i_2 i_3 i_4} =
!     a_{i_1}\, b_{i_2}\, c_{i_3}\, d_{i_4}$$
!
! Examples
!
! - [test 36](|base|Utility/examples/OuterProd_test_36.F90)

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r1r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand, a vector
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand, a vector
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand, a vector
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand, a vector
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(d, 1))
    !! outer product of `a`, `b`, `c` and `d`, a rank-4 array
  END FUNCTION OuterProd_r1r1r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1, rank-1 and rank-2 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 5.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5} = a_{i_1} b_{i_2} c_{i_3} d_{i_4 i_5} $$
!
! Examples
!
! - [test 37](|base|Utility/examples/OuterProd_test_37.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r1r2(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:, :)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(d, 1), &
                     SIZE(d, 2))
    !! outer product, shape `[SIZE(a), SIZE(b), SIZE(c), SHAPE(d)]`
  END FUNCTION OuterProd_r1r1r1r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1, rank-1 and rank-3 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!      a_{i_1} b_{i_2} c_{i_3} d_{i_4 i_5 i_6} $$
!
! Examples
!
! - [test 38](|base|Utility/examples/OuterProd_test_38.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r1r3(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:, :, :)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(d, 1), &
                     SIZE(d, 2), SIZE(d, 3))
    !! outer product, shape `[SIZE(a), SIZE(b), SIZE(c), SHAPE(d)]`
  END FUNCTION OuterProd_r1r1r1r3
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1, rank-2 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 5.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5} = a_{i_1} b_{i_2} c_{i_3 i_4} d_{i_5} $$
!
! Examples
!
! - [test 39](|base|Utility/examples/OuterProd_test_39.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r2r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(c, 2), &
                     SIZE(d, 1))
    !! outer product, shape `[SIZE(a), SIZE(b), SHAPE(c), SIZE(d)]`
  END FUNCTION OuterProd_r1r1r2r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1, rank-2 and rank-2 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!      a_{i_1} b_{i_2} c_{i_3 i_4} d_{i_5 i_6} $$
!
! Examples
!
! - [test 40](|base|Utility/examples/OuterProd_test_40.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r2r2(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:, :)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(c, 2), &
                     SIZE(d, 1), SIZE(d, 2))
    !! outer product, shape `[SIZE(a), SIZE(b), SHAPE(c), SHAPE(d)]`
  END FUNCTION OuterProd_r1r1r2r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-1, rank-3 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!      a_{i_1} b_{i_2} c_{i_3 i_4 i_5} d_{i_6} $$
!
! Examples
!
! - [test 41](|base|Utility/examples/OuterProd_test_41.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r1r3r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:, :, :)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(c, 1), SIZE(c, 2), &
                     SIZE(c, 3), SIZE(d, 1))
    !! outer product, shape `[SIZE(a), SIZE(b), SHAPE(c), SIZE(d)]`
  END FUNCTION OuterProd_r1r1r3r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-2, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 5.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5} = a_{i_1} b_{i_2 i_3} c_{i_4} d_{i_5} $$
!
! Examples
!
! - [test 42](|base|Utility/examples/OuterProd_test_42.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r2r1r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(c, 1), &
                     SIZE(d, 1))
    !! outer product, shape `[SIZE(a), SHAPE(b), SIZE(c), SIZE(d)]`
  END FUNCTION OuterProd_r1r2r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                  OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-2, rank-1 and rank-2 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!      a_{i_1} b_{i_2 i_3} c_{i_4} d_{i_5 i_6} $$
!
! Examples
!
! - [test 43](|base|Utility/examples/OuterProd_test_43.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r2r1r2(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:, :)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(c, 1), &
                     SIZE(d, 1), SIZE(d, 2))
    !! outer product, shape `[SIZE(a), SHAPE(b), SIZE(c), SHAPE(d)]`
  END FUNCTION OuterProd_r1r2r1r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-2, rank-2 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!      a_{i_1} b_{i_2 i_3} c_{i_4 i_5} d_{i_6} $$
!
! Examples
!
! - [test 44](|base|Utility/examples/OuterProd_test_44.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r2r2r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(c, 1), &
                     SIZE(c, 2), SIZE(d, 1))
    !! outer product, shape `[SIZE(a), SHAPE(b), SHAPE(c), SIZE(d)]`
  END FUNCTION OuterProd_r1r2r2r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-1, rank-3, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!      a_{i_1} b_{i_2 i_3 i_4} c_{i_5} d_{i_6} $$
!
! Examples
!
! - [test 45](|base|Utility/examples/OuterProd_test_45.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r1r3r1r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:, :, :)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(b, 1), SIZE(b, 2), SIZE(b, 3), &
                     SIZE(c, 1), SIZE(d, 1))
    !! outer product, shape `[SIZE(a), SHAPE(b), SIZE(c), SIZE(d)]`
  END FUNCTION OuterProd_r1r3r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-1, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 5.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5} = a_{i_1 i_2} b_{i_3} c_{i_4} d_{i_5} $$
!
! Examples
!
! - [test 46](|base|Utility/examples/OuterProd_test_46.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r1r1r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(c, 1), &
                     SIZE(d, 1))
    !! outer product, shape `[SHAPE(a), SIZE(b), SIZE(c), SIZE(d)]`
  END FUNCTION OuterProd_r2r1r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-1, rank-1 and rank-2 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2} b_{i_3} c_{i_4} d_{i_5 i_6} $$
!
! Examples
!
! - [test 47](|base|Utility/examples/OuterProd_test_47.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r1r1r2(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:, :)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(c, 1), &
                     SIZE(d, 1), SIZE(d, 2))
    !! outer product, shape `[SHAPE(a), SIZE(b), SIZE(c), SHAPE(d)]`
  END FUNCTION OuterProd_r2r1r1r2
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-1, rank-2 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2} b_{i_3} c_{i_4 i_5} d_{i_6} $$
!
! Examples
!
! - [test 48](|base|Utility/examples/OuterProd_test_48.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r1r2r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:, :)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(c, 1), &
                     SIZE(c, 2), SIZE(d, 1))
    !! outer product, shape `[SHAPE(a), SIZE(b), SHAPE(c), SIZE(d)]`
  END FUNCTION OuterProd_r2r1r2r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-2, rank-2, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2} b_{i_3 i_4} c_{i_5} d_{i_6} $$
!
! Examples
!
! - [test 49](|base|Utility/examples/OuterProd_test_49.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r2r2r1r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:, :)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(b, 1), SIZE(b, 2), &
                     SIZE(c, 1), SIZE(d, 1))
    !! outer product, shape `[SHAPE(a), SHAPE(b), SIZE(c), SIZE(d)]`
  END FUNCTION OuterProd_r2r2r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!                                                                   OuterProd
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-12-19
! summary: Outer product of rank-3, rank-1, rank-1 and rank-1 arrays
!
! Returns the outer product of `a`, `b`, `c` and `d`.
! The result has rank 6.
! Its shape is the shapes of the operands, one after another.
!
! Each entry is the product of one entry from each operand.
!
! Formula:
!   $$ ans_{i_1 i_2 i_3 i_4 i_5 i_6} =
!     a_{i_1 i_2 i_3} b_{i_4} c_{i_5} d_{i_6} $$
!
! Examples
!
! - [test 50](|base|Utility/examples/OuterProd_test_50.F90)
!
! See also: [[OuterProd_r1r1r1r1]]

INTERFACE OuterProd
  MODULE PURE FUNCTION OuterProd_r3r1r1r1(a, b, c, d) RESULT(ans)
    REAL(DFP), INTENT(IN) :: a(:, :, :)
    !! first operand
    REAL(DFP), INTENT(IN) :: b(:)
    !! second operand
    REAL(DFP), INTENT(IN) :: c(:)
    !! third operand
    REAL(DFP), INTENT(IN) :: d(:)
    !! fourth operand
    REAL(DFP) :: ans(SIZE(a, 1), SIZE(a, 2), SIZE(a, 3), SIZE(b, 1), &
                     SIZE(c, 1), SIZE(d, 1))
    !! outer product, shape `[SHAPE(a), SIZE(b), SIZE(c), SIZE(d)]`
  END FUNCTION OuterProd_r3r1r1r1
END INTERFACE OuterProd

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ProductUtility
