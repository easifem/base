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
! date: 2021-03-06
! summary: Methods for converting the layout of dense matrices.
!
! This module changes the layout of dense arrays.
! It does three jobs.
!
! - It changes the storage format of a square matrix between `FMT_DOF`
!   and `FMT_NODES`.
! - It converts a rank-4 array (a block matrix) to a rank-2 matrix.
! - It converts a rank-6 array to a rank-4 array.
!
! The module has three generic interfaces.
!
! - `Convert` allocates the output `to` itself.
! - `Convert_` writes into a `to` that the caller allocated. It fills
!   only the leading part of `to`. It returns the size of that part in
!   `nrow` and `ncol`, or in `dim1` to `dim4`.
! - `ConvertSafe` also writes into a `to` of the caller. The shape of
!   `to` must match the result exactly. It exists for the
!   storage-format change only.
MODULE ConvertUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: Convert
PUBLIC :: Convert_
PUBLIC :: ConvertSafe

!----------------------------------------------------------------------------
!                                                   Convert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Change the storage format of a square dense matrix.
!
! This routine reorders the rows and columns of the square matrix `from`.
! It stores the result in `to`, in the format that `conversion` selects.
! It gives `to` the shape `(nns*tdof, nns*tdof)`.
!
! The two formats are as follows.
!
! - `FMT_DOF` stores all nodes of dof 1, then all nodes of dof 2, and
!   so on. Element matrices usually use this format.
! - `FMT_NODES` stores all dofs of node 1, then all dofs of node 2, and
!   so on. Global (tangent) matrices usually use this format.
!
! Use it before setting or adding values in [[CSRMatrix_]].
!
! If `conversion` is neither `DofToNodes` nor `NodesToDOF`, `to` is a
! copy of `from`.
!
! @note
! All dofs must have the same interpolation order. Hence `from` must be
! square, with `nns*tdof` rows.
! @endnote
!
! Formula:
!   Let $N$ be `nns` and $t$ be `tdof`. For a node $n$ and a dof $d$,
!   the position in each format is
!
!   $$ j_{node}(n,d) = (n-1)\,t + d, \qquad j_{dof}(n,d) = (d-1)\,N + n $$
!
!   For `conversion = DofToNodes`
!
!   $$ to(j_{node}(n,d),\, j_{node}(n',d')) =
!   from(j_{dof}(n,d),\, j_{dof}(n',d')) $$
!
!   For `conversion = NodesToDOF`, $j_{node}$ and $j_{dof}$ swap roles.
!
! Examples
!
! - [test 1](|base|ConvertUtility/examples/Convert_test_1.F90)
!   with `DofToNodes`
! - [test 2](|base|ConvertUtility/examples/Convert_test_2.F90)
!   with `NodesToDOF`
! - [test 3](|base|ConvertUtility/examples/Convert_test_3.F90)
!   round trip
! - [test 6](|base|ConvertUtility/examples/Convert_test_6.F90)
!   with an unknown `conversion`
!
! See also: [[ConvertUtility:obj_Convert_1]]

INTERFACE Convert
  MODULE PURE SUBROUTINE obj_Convert1(from, to, conversion, nns, tdof)
    REAL(DFP), INTENT(IN) :: from(:, :)
    !! square matrix in the source format, size `(nns*tdof, nns*tdof)`
    REAL(DFP), INTENT(INOUT), ALLOCATABLE :: to(:, :)
    !! matrix in the target format, allocated with the same size
    INTEGER(I4B), INTENT(IN) :: conversion
    !! `NodesToDOF` or `DofToNodes`
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space
    INTEGER(I4B), INTENT(IN) :: tdof
    !! number of degrees of freedom per node
  END SUBROUTINE obj_Convert1
END INTERFACE Convert

!----------------------------------------------------------------------------
!                                                                 Convert_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2025-11-20
! summary: Change the storage format of a square matrix, no allocation.
!
! This routine does the same conversion as [[ConvertUtility:obj_Convert1]].
! The caller allocates `to`. The routine writes only the block
! `to(1:nrow, 1:ncol)` and leaves the rest of `to` unchanged.
!
! Both `from` and `to` can be larger than the matrix. The routine reads
! only the block `from(1:nrow, 1:ncol)`.
!
! @note
! `from` and `to` must have at least `nns*tdof` rows and `nns*tdof`
! columns.
! @endnote
!
! Changes:
!   - 2026-12-12: `from` can be larger than the matrix
!
! Formula:
!   $$ nrow = ncol = N\,t $$
!
!   The block `to(1:nrow, 1:ncol)` follows the formula of
!   [[ConvertUtility:obj_Convert1]], with $N$ = `nns` and $t$ = `tdof`.
!
! Examples
!
! - [test 4](|base|ConvertUtility/examples/Convert_test_4.F90)
! - [test 6](|base|ConvertUtility/examples/Convert_test_6.F90)
!   with an unknown `conversion`
! - [test 13](|base|ConvertUtility/examples/Convert_test_13.F90)
!   with a `from` larger than the matrix
!
! See also: [[ConvertUtility:obj_Convert1]]

INTERFACE Convert_
  MODULE PURE SUBROUTINE obj_Convert_1( &
    from, to, conversion, nns, tdof, nrow, ncol)
    REAL(DFP), INTENT(IN) :: from(:, :)
    !! matrix in the source format, at least `(nns*tdof, nns*tdof)`
    REAL(DFP), INTENT(INOUT) :: to(:, :)
    !! output buffer, at least `(nns*tdof, nns*tdof)`
    INTEGER(I4B), INTENT(IN) :: conversion
    !! `NodesToDOF` or `DofToNodes`
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space
    INTEGER(I4B), INTENT(IN) :: tdof
    !! number of degrees of freedom per node
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `to`, equal to `nns*tdof`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `to`, equal to `nns*tdof`
  END SUBROUTINE obj_Convert_1
END INTERFACE Convert_

!----------------------------------------------------------------------------
!                                                   Convert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Change the storage format of a dense matrix, shape must match.
!
! This routine does the same conversion as [[ConvertUtility:obj_Convert1]].
! It does not allocate `to`. The caller must give `to` the exact shape
! `(nns*tdof, nns*tdof)`.
!
! If `conversion` is neither `DofToNodes` nor `NodesToDOF`, `to` is a
! copy of `from`.
!
! @note
! All dofs must have the same interpolation order. Hence `from` must be
! square, with `nns*tdof` rows.
! @endnote
!
! Formula:
!   $$ to = T^{\top}\, from \, T $$
!
!   Here $T$ is a permutation matrix. It maps the positions of one
!   format to the positions of the other, as in
!   [[ConvertUtility:obj_Convert1]]. The routine only moves the entries.
!   It does not form $T$.
!
! Examples
!
! - [test 5](|base|ConvertUtility/examples/Convert_test_5.F90)
! - [test 6](|base|ConvertUtility/examples/Convert_test_6.F90)
!   with an unknown `conversion`
! - [test 12](|base|ConvertUtility/examples/Convert_test_12.F90)
!   with an infinite entry
!
! See also: [[ConvertUtility:obj_Convert1]]

INTERFACE ConvertSafe
  MODULE PURE SUBROUTINE obj_ConvertSafe1(from, to, conversion, nns, tdof)
    REAL(DFP), INTENT(IN) :: from(:, :)
    !! square matrix in the source format, size `(nns*tdof, nns*tdof)`
    REAL(DFP), INTENT(INOUT) :: to(:, :)
    !! matrix in the target format, size `(nns*tdof, nns*tdof)`
    INTEGER(I4B), INTENT(IN) :: conversion
    !! `NodesToDOF` or `DofToNodes`
    INTEGER(I4B), INTENT(IN) :: nns
    !! number of nodes in space
    INTEGER(I4B), INTENT(IN) :: tdof
    !! number of degrees of freedom per node
  END SUBROUTINE obj_ConvertSafe1
END INTERFACE ConvertSafe

!----------------------------------------------------------------------------
!                                                    Convert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Convert a rank-4 array to a rank-2 block matrix.
!
! This routine packs a rank-4 array into a rank-2 block matrix.
! Space-time FEM is a typical use.
!
! - The first two indices of `from` are spatial nodes.
! - The last two indices of `from` are temporal nodes.
! - The slice `from(:, :, a, b)` is block `(a, b)` of `to`.
!
! Let `nk` be `SIZE(from, k)`. The routine gives `to` the shape
! `(n1*n3, n2*n4)`.
!
! Formula:
!   $$ to((a-1)\,n_1 + i,\ (b-1)\,n_2 + j) = from(i,j,a,b) $$
!
! Examples
!
! - [test 7](|base|ConvertUtility/examples/Convert_test_7.F90)
!
! See also: [[ConvertUtility:obj_Convert_2]]

INTERFACE Convert
  MODULE PURE SUBROUTINE obj_Convert2(from, to)
    REAL(DFP), INTENT(IN) :: from(:, :, :, :)
    !! array with indices `(i, j, a, b)`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: to(:, :)
    !! block matrix, allocated with the shape `(n1*n3, n2*n4)`
  END SUBROUTINE obj_Convert2
END INTERFACE Convert

!----------------------------------------------------------------------------
!                                                                 Convert_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-03-03
! summary: Convert a rank-4 array to a rank-2 matrix, no allocation.
!
! This routine does the same conversion as [[ConvertUtility:obj_Convert2]].
! The caller allocates `to`. The routine writes only the block
! `to(1:nrow, 1:ncol)` and leaves the rest of `to` unchanged.
!
! Let `nk` be `SIZE(from, k)`. Then `nrow` is `n1*n3` and `ncol` is
! `n2*n4`.
!
! @note
! `to` must have at least `n1*n3` rows and `n2*n4` columns.
! @endnote
!
! Formula:
!   $$ to((a-1)\,n_1 + i,\ (b-1)\,n_2 + j) = from(i,j,a,b) $$
!
! Examples
!
! - [test 8](|base|ConvertUtility/examples/Convert_test_8.F90)
!
! See also: [[ConvertUtility:obj_Convert2]]

INTERFACE Convert_
  MODULE PURE SUBROUTINE obj_Convert_2(from, to, nrow, ncol)
    REAL(DFP), INTENT(IN) :: from(:, :, :, :)
    !! array with indices `(i, j, a, b)`
    REAL(DFP), INTENT(INOUT) :: to(:, :)
    !! output buffer, at least `(n1*n3, n2*n4)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written in `to`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written in `to`
  END SUBROUTINE obj_Convert_2
END INTERFACE Convert_

!----------------------------------------------------------------------------
!                                                    Convert@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-06
! summary: Convert a rank-6 array to a rank-4 array.
!
! This routine converts each rank-4 slice `from(:, :, :, :, a, b)` to a
! rank-2 block matrix, as [[ConvertUtility:obj_Convert2]] does. It stores
! the matrix in `to(:, :, a, b)`.
!
! Let `nk` be `SIZE(from, k)`. The routine gives `to` the shape
! `(n1*n3, n2*n4, n5, n6)`.
!
! Formula:
!   $$ to((k-1)\,n_1 + i,\ (l-1)\,n_2 + j,\ a,\ b) = from(i,j,k,l,a,b) $$
!
! Examples
!
! - [test 9](|base|ConvertUtility/examples/Convert_test_9.F90)
!
! See also: [[ConvertUtility:obj_Convert_3]]

INTERFACE Convert
  MODULE PURE SUBROUTINE obj_Convert3(from, to)
    REAL(DFP), INTENT(IN) :: from(:, :, :, :, :, :)
    !! array with indices `(i, j, k, l, a, b)`
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: to(:, :, :, :)
    !! array with indices `(I, J, a, b)`, allocated with the shape
    !! `(n1*n3, n2*n4, n5, n6)`
  END SUBROUTINE obj_Convert3
END INTERFACE Convert

!----------------------------------------------------------------------------
!                                                                 Convert_
!----------------------------------------------------------------------------

!> author: Shion Shimizu
! date: 2025-03-03
! summary: Convert a rank-6 array to a rank-4 array, no allocation.
!
! This routine does the same conversion as [[ConvertUtility:obj_Convert3]].
! The caller allocates `to`. The routine writes only the block
! `to(1:dim1, 1:dim2, 1:dim3, 1:dim4)` and leaves the rest unchanged.
!
! Let `nk` be `SIZE(from, k)`. Then `dim1` is `n1*n3`, `dim2` is
! `n2*n4`, `dim3` is `n5` and `dim4` is `n6`.
!
! @note
! `to` must have at least `dim1`, `dim2`, `dim3` and `dim4` entries in
! its four dimensions.
! @endnote
!
! Formula:
!   $$ to((k-1)\,n_1 + i,\ (l-1)\,n_2 + j,\ a,\ b) = from(i,j,k,l,a,b) $$
!
! Examples
!
! - [test 10](|base|ConvertUtility/examples/Convert_test_10.F90)
! - [test 11](|base|ConvertUtility/examples/Convert_test_11.F90)
!   with an empty `from`
!
! See also: [[ConvertUtility:obj_Convert3]]

INTERFACE Convert_
  MODULE PURE SUBROUTINE obj_Convert_3(from, to, dim1, dim2, dim3, dim4)
    REAL(DFP), INTENT(IN) :: from(:, :, :, :, :, :)
    !! array with indices `(i, j, k, l, a, b)`
    REAL(DFP), INTENT(INOUT) :: to(:, :, :, :)
    !! output buffer, at least `(n1*n3, n2*n4, n5, n6)`
    INTEGER(I4B), INTENT(OUT) :: dim1
    !! extent written in the first dimension of `to`
    INTEGER(I4B), INTENT(OUT) :: dim2
    !! extent written in the second dimension of `to`
    INTEGER(I4B), INTENT(OUT) :: dim3
    !! extent written in the third dimension of `to`
    INTEGER(I4B), INTENT(OUT) :: dim4
    !! extent written in the fourth dimension of `to`
  END SUBROUTINE obj_Convert_3
END INTERFACE Convert_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ConvertUtility
