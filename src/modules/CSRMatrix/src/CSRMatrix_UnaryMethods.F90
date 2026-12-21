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

!> author: Vikas Sharma, Ph. D.
! date:         22 March 2021
! summary:         UnaryMethods operator for [[SparseMaatrix_]]
!
! The plan is to include the following procedures of Sparsekit in this
! module.
!
! | procedure | description |
! |---|---|
! | `CSRGetSubmatrix` | extracts a submatrix from a sparse matrix |
! | `CSRFilter` | filters elements from a matrix according to their magnitude |
! | `CSRSort` | sorts the elements in increasing order of columns |
! | `CSRCleanUp` | clean up the CSR format matrix, remove duplicate entry, etc |
! | `CSRTransposeInPlace` | in-place transposition routine |
! | `CSRCopy` | copy of a matrix into another matrix (both stored csr) |
! | `CSRGetElement` | returns a(i,j) for any (i,j) from a CSR-stored matrix. |
! | `CSRGetDiagonal` | extracts a specified diagonal from a matrix. |
! | `CSRGetLower` | extracts lower triangular part |
! | `CSRGetUpper` | extracts upper triangular part |
! | `CSRGetLowerLevels` | gets the level scheduling structure for lower triangular matrices |
! | `CSRApplyMask` | extracts C = A mask M |
! | `CSRPermuteRows` | permutes the rows of a matrix (B = P A) |
! | `CSRPermuteColumns` | permutes the columns of a matrix (B = A Q) |
! | `CSRPermute` | permutes both the rows and columns of a matrix (B = P A Q ) |
! | `CSRGetRowsAt` | general extraction routine (extracts arbitrary rows) |
! | `CSRGetRowsPermuteColumns` | general submatrix permutation/extraction routine |
! | `PermuteRealVector` | permutes a real vector (in-place) |
! | `PermuteIntVector` | permutes an integer vector (in-place) |
! | `CSRGetRowMaxAbs` | returns the max absolute value in each row of the matrix |
! | `CSRGetDiagonalPositions` | returns the positions of the diagonal elements in A. |
! | `CSRSplitBlockDiagonal` | extracts the main diagonal blocks of a matrix. |
! | `CSRGetLowerUpperBandwidth` | returns the bandwidth information on a matrix. |
! | `CSRGetBlockSize` | finds the block-size of a matrix. |
! | `CSRCheckBlockSize` | checks whether a given integer is the block size of A. |
! | `CSRGetDiagonalInfo` | obtains information on the diagonals of A. |
! | `CSRMatMulCount` | gets number of nonzeros in each row of A*B (as well as NNZ) |
! | `CSRAddCount` | gets number of nonzeros in each row of A+B (as well as NNZ) |
! | `CSRGetRowNorms` | computes the norms of the rows of A |
! | `CSRGetColumnNorms` | computes the norms of the columns of A |
! | `CSRNormalizeRows` | scales the rows of a matrix by their norms. |
! | `CSRNormalizeColumns` | scales the columns of a matrix by their norms. |
! | `CSRAddBlock` | Adds a matrix B into a block of A. |
! | `CSRGetUpperStart` | Collects the first elements of each row of the upper triangular portion of the matrix |
! | `CSRGetRows` | extracts given rows from a matrix in CSR format. |
! | `CSRGetBlockRows` | Finds block row partitioning of matrix in CSR format |
! | `CSRGetBlockColumns` | Finds block column partitioning of matrix in CSR format |
! | `MergeBlockPartitions` | Merges block partitionings, for conformal row/col pattern |

MODULE CSRMatrix_UnaryMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_, RealMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: Convert
PUBLIC :: ColumnSORT
PUBLIC :: RemoveDuplicates
PUBLIC :: Clean
PUBLIC :: Copy
PUBLIC :: Get
PUBLIC :: DropEntry
PUBLIC :: GetTRANSPOSE
PUBLIC :: GetDiagonal
PUBLIC :: GetLowerTriangle
PUBLIC :: GetUpperTriangle
PUBLIC :: PermuteRow
PUBLIC :: PermuteColumn
PUBLIC :: Permute
PUBLIC :: GetSym
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: SCAL

!----------------------------------------------------------------------------
!                                                               Scal@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-17
! summary:  Scale the matrix
!
! Multiplies every stored value of `obj` by `a`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Scal_test_1.F90)

INTERFACE Scal
  MODULE SUBROUTINE obj_Scal(obj, a)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix to scale
    REAL(DFP), INTENT(IN) :: a
    !! scale factor
  END SUBROUTINE obj_Scal
END INTERFACE Scal

!----------------------------------------------------------------------------
!                                                              Convert@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Converts CSR arrays to a dense matrix
!
! Converts a matrix given by the CSR arrays `A`, `IA` and `JA` into a
! dense matrix `mat`.
! The routine reallocates `mat` with size `nrow` by `ncol` and sets it
! to zero first.
! `nrow` is `SIZE(IA) - 1`.
! If `ncol` is absent, the number of columns is the larger of `nrow`
! and the largest column index in `JA`.
! A square matrix gives a square `mat`, and a wide matrix fits.
! Use it for debugging.
!
! @note
! Give `ncol` for a matrix whose last columns have no entries.
! @endnote
!
! @warning
! `ncol` must not be smaller than the largest column index in `JA`.
! In a Debug build the routine stops with `ERROR STOP`.
! In a Release build it skips the entries beyond column `ncol`.
! @endwarning
!
! Changes:
!
! - 2026-12-06: Added `ncol`. The number of columns no longer equals
!   `nrow` when `JA` has a larger column index.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Convert_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Convert_test_2.F90)
!
! See also: [[obj_Convert2]], [[obj_Convert3]]

INTERFACE Convert
  MODULE PURE SUBROUTINE obj_Convert1(A, IA, JA, mat, ncol)
    REAL(DFP), INTENT(IN) :: A(:)
    !! stored values, in CSR format
    INTEGER(I4B), INTENT(IN) :: IA(:)
    !! row pointers, in CSR format; the number of rows is `SIZE(IA) - 1`
    INTEGER(I4B), INTENT(IN) :: JA(:)
    !! column indices, in CSR format
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: mat(:, :)
    !! dense matrix, reallocated to `nrow` by `ncol`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ncol
    !! number of columns of `mat`; default is
    !! `MAX(nrow, MAXVAL(JA))`
  END SUBROUTINE obj_Convert1
END INTERFACE Convert

!----------------------------------------------------------------------------
!                                                              Convert@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Converts a `CSRMatrix_` to a dense matrix
!
! Copies the sparse matrix `From` into the dense matrix `To`.
! The routine reallocates `To` to the size of `From` and sets it to zero
! first.
! The assignment `To = From` calls this routine too.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Convert_test_1.F90)
!
! See also: [[obj_Convert1]], [[obj_Convert3]]

INTERFACE Convert
  MODULE PURE SUBROUTINE obj_Convert2(To, From)
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: To(:, :)
    !! dense matrix, reallocated to the number of rows and columns of `From`
    TYPE(CSRMatrix_), INTENT(IN) :: From
    !! sparse matrix to convert
  END SUBROUTINE obj_Convert2
END INTERFACE Convert

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Convert2
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                              Convert@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Converts a `CSRMatrix_` to a `RealMatrix_`
!
! Copies the sparse matrix `From` into the dense component `To%val`.
! It then sets the total dimension of `To` to 2.
! The assignment `To = From` calls this routine too.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Convert_test_1.F90)
!
! See also: [[obj_Convert1]], [[obj_Convert2]]

INTERFACE Convert
  MODULE PURE SUBROUTINE obj_Convert3(To, From)
    TYPE(RealMatrix_), INTENT(INOUT) :: To
    !! dense matrix that receives the values
    TYPE(CSRMatrix_), INTENT(IN) :: From
    !! sparse matrix to convert
  END SUBROUTINE obj_Convert3
END INTERFACE Convert

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Convert3
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                           ColumnSORT@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-23
! summary: Sorts the column indices in each row
!
! Sorts the entries of each row of `obj` in increasing order of their
! column indices.
! The routine then marks the matrix as sorted.
!
! If `isValues` is `.TRUE.`, the stored values move together with their
! column indices.
! If it is `.FALSE.`, the values are not touched.
!
! If `isDiagStored` is true, `idiag` gets the new positions of the
! diagonal entries.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/ColumnSORT_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/ColumnSORT_test_2.F90)

INTERFACE ColumnSORT
  MODULE SUBROUTINE obj_ColumnSORT(obj, isValues)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix to sort
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isValues
    !! if `.TRUE.`, the values move with their columns; default `.TRUE.`
  END SUBROUTINE obj_ColumnSORT
END INTERFACE ColumnSORT

!----------------------------------------------------------------------------
!                                                     RemoveDuplicates@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Removes duplicate entries from the sparse matrix
!
! Removes repeated entries of the same row and column from `obj`.
! If `isValues` is `.TRUE.`, the routine adds the values of the repeated
! entries.
! The routine then updates the sparsity of `obj`.
! `nnz` becomes `IA(nrow + 1) - 1`.
! `JA` and `A` shrink to `nnz` entries.
! If `isDiagStored` is true, `idiag` gets the new positions of the
! diagonal entries.
!
! @note
! If `isValues` is `.FALSE.`, only the pattern changes.
! The old values no longer match the pattern, so all values become 0.
! @endnote
!
! Changes:
!
! - 2026-12-06: `isValues` is now used. Before, the routine ignored it.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/RemoveDuplicates_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/RemoveDuplicates_test_2.F90)
!
! See also: [[obj_Clean]]

INTERFACE RemoveDuplicates
  MODULE SUBROUTINE obj_RemoveDuplicates(obj, isValues)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix to clean
    LOGICAL(LGT), INTENT(IN), OPTIONAL :: isValues
    !! if `.TRUE.`, duplicate values are added; if `.FALSE.`, all values
    !! become 0; default `.TRUE.`
  END SUBROUTINE obj_RemoveDuplicates
END INTERFACE RemoveDuplicates

!----------------------------------------------------------------------------
!                                                                Clean@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Cleans the sparse matrix
!
! Removes unwanted entries from `obj` and can reorder the rest.
! The task depends on `ExtraOption`.
! The routine then updates the sparsity of `obj`.
! `nnz` becomes `IA(nrow + 1) - 1`.
! `JA` and `A` shrink to `nnz` entries.
! If `isDiagStored` is true, `idiag` gets the new positions of the
! diagonal entries.
!
! @note
! If `isValues` is `.FALSE.` and `ExtraOption` is not 0, only the
! pattern changes.
! The old values no longer match the pattern, so all values become 0.
! @endnote
!
! Changes:
!
! - 2026-12-06: With `isValues` `.FALSE.`, the values become 0. Before,
!   the routine left stale values.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Clean_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Clean_test_2.F90)
!
! See also: [[obj_RemoveDuplicates]], [[obj_ColumnSORT]]

INTERFACE Clean
  MODULE SUBROUTINE obj_Clean(obj, isValues, ExtraOption)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix to clean
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isValues
    !! if `.TRUE.`, the values follow the pattern; otherwise all values
    !! become 0 (unless `ExtraOption` is 0); default `.TRUE.`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ExtraOption
    !! task to perform; default 1.
    !! 0: do nothing.
    !! 1: remove duplicates and zeros, if any.
    !! 2: remove duplicates and perform partial ordering.
    !! 3: remove duplicates and sort by increasing column index.
  END SUBROUTINE obj_Clean
END INTERFACE Clean

!----------------------------------------------------------------------------
!                                                                 Copy@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-23
! summary: Copies a sparse matrix into another one
!
! Copies `From` into `To`.
! This is the same as the assignment `To = From`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Copy_test_1.F90)

INTERFACE Copy
  MODULE SUBROUTINE obj_Copy(From, To)
    TYPE(CSRMatrix_), INTENT(IN) :: From
    !! matrix to copy
    TYPE(CSRMatrix_), INTENT(INOUT) :: To
    !! copy of `From`
  END SUBROUTINE obj_Copy
END INTERFACE Copy

!----------------------------------------------------------------------------
!                                                                 get@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Returns one entry of the matrix
!
! Returns the entry in row `i` and column `j` of `obj`.
! If the entry is not stored, the result is zero.
!
! Returns:
!   Ans : REAL(DFP) - value at row `i` and column `j`
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Get_test_1.F90)

INTERFACE Get
  MODULE FUNCTION obj_Get1(obj, i, j) RESULT(Ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: i, j
    !! row index `i` and column index `j`
    REAL(DFP) :: Ans
    !! value at row `i` and column `j`
  END FUNCTION obj_Get1
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                              Filter@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Drops small entries of a matrix and stores the result in
!  another matrix
!
! Removes the entries of `objIn` that are small.
! The remaining entries form the matrix `objOut`.
! The matrix `objIn` does not change.
!
! The argument `option` selects which entries count as small.
!
! 1. The routine drops an entry if its absolute value is less than
!    `droptol`.
! 2. The routine drops an entry if its absolute value is less than
!    `droptol` times the Euclidean norm of its row.
! 3. The routine drops an entry if its absolute value is less than
!    `droptol` times the largest absolute value in its row.
!
! Debug builds check the error code of the Sparsekit routine `CSRFilter`.
! On an error they write a message to `stderr` and leave `objOut`
! unchanged.
!
! Changes:
!
!   - Debug check of the error code of `CSRFilter` (easifem/base#1020).
!   - 2026-12-20: fixed the number of columns for a matrix that is not
!     square
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/DropEntry_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/DropEntry_test_2.F90)
!   for matrices that are not square

INTERFACE DropEntry
  MODULE SUBROUTINE obj_DropEntry(objIn, objOut, droptol, option)
    TYPE(CSRMatrix_), INTENT(IN) :: objIn
    !! input matrix
    TYPE(CSRMatrix_), INTENT(INOUT) :: objOut
    !! matrix with the small entries removed
    REAL(DFP), INTENT(IN) :: droptol
    !! drop tolerance
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: option
    !! dropping strategy, 1, 2 or 3; default 1
  END SUBROUTINE obj_DropEntry
END INTERFACE DropEntry

!----------------------------------------------------------------------------
!                                                          Transpose@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Transposes the sparse matrix in place
!
! Replaces `obj` by its transpose.
! `obj` can be rectangular.
! The routine swaps `nrow` and `ncol`.
! `IA` gets the size `ncol + 1` of the old matrix.
! The routine then sorts the column indices of each row.
! It also swaps the row and column degree-of-freedom data,
! `idof` and `jdof`.
!
! If `isDiagStored` is true, the routine finds the new positions of
! the diagonal entries and stores them in `idiag`.
!
! @note
! If the transposition fails, the routine prints an error message and
! stops the program.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetTRANSPOSE_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/GetTRANSPOSE_test_2.F90)

INTERFACE GetTRANSPOSE
  MODULE SUBROUTINE obj_Transpose(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix to transpose; it holds the transpose on return
  END SUBROUTINE obj_Transpose
END INTERFACE GetTRANSPOSE

!----------------------------------------------------------------------------
!                                                         getDiagonal@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Returns a diagonal of the sparse matrix and its positions
!
! Extracts one diagonal of `obj` into `diag`.
! The diagonal holds the entries `a(i,j)` with `j - i = offset`.
! The value `offset = 0` selects the main diagonal.
!
! The routine also returns `idiag`.
! It holds the position of each diagonal entry in the stored values of `obj`.
! A zero in `idiag(i)` means that row `i` has no entry on this diagonal.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetDiagonal_test_1.F90)
!
! See also: [[obj_getDiagonal2]]

INTERFACE GetDiagonal
  MODULE SUBROUTINE obj_getDiagonal1(obj, diag, idiag, offset)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: diag(:)
    !! entries of the selected diagonal
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: idiag(:)
    !! position of each diagonal entry in the stored values; 0 if absent
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: offset
    !! offset `j - i` of the wanted diagonal; default 0
  END SUBROUTINE obj_getDiagonal1
END INTERFACE GetDiagonal

!----------------------------------------------------------------------------
!                                                         getDiagonal@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Returns a diagonal of the sparse matrix
!
! Extracts one diagonal of `obj` into `diag`.
! The diagonal holds the entries `a(i,j)` with `j - i = offset`.
! The value `offset = 0` selects the main diagonal.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetDiagonal_test_1.F90)
!
! See also: [[obj_getDiagonal1]]

INTERFACE GetDiagonal
  MODULE SUBROUTINE obj_getDiagonal2(obj, diag, offset)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: diag(:)
    !! entries of the selected diagonal
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: offset
    !! offset `j - i` of the wanted diagonal; default 0
  END SUBROUTINE obj_getDiagonal2
END INTERFACE GetDiagonal

!----------------------------------------------------------------------------
!                                                    getLowerTriangle@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Returns the lower triangular part of the sparse matrix
!
! Copies the entries of `obj` on and below the main diagonal into `L`.
! The matrix `obj` does not change.
!
! Changes:
!   - 2026-12-20: fixed the number of columns for a matrix that is not
!     square
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetLowerTriangle_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/GetLowerTriangle_test_2.F90)
!   for matrices that are not square
!
! See also: [[obj_getUpperTriangle]]

INTERFACE GetLowerTriangle
  MODULE SUBROUTINE obj_getLowerTriangle(obj, L)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    TYPE(CSRMatrix_), INTENT(INOUT) :: L
    !! lower triangular part of `obj`
  END SUBROUTINE obj_getLowerTriangle
END INTERFACE GetLowerTriangle

!----------------------------------------------------------------------------
!                                                    getUpperTriangle@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-15
! summary: Returns the upper triangular part of the sparse matrix
!
! Copies the entries of `obj` on and above the main diagonal into `U`.
! The matrix `obj` does not change.
!
! Changes:
!   - 2026-12-20: fixed the number of columns for a matrix that is not
!     square
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetUpperTriangle_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/GetUpperTriangle_test_2.F90)
!   for matrices that are not square
!
! See also: [[obj_getLowerTriangle]]

INTERFACE GetUpperTriangle
  MODULE SUBROUTINE obj_getUpperTriangle(obj, U)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    TYPE(CSRMatrix_), INTENT(INOUT) :: U
    !! upper triangular part of `obj`
  END SUBROUTINE obj_getUpperTriangle
END INTERFACE GetUpperTriangle

!----------------------------------------------------------------------------
!                                                         PermuteRow@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-28
! summary: Permutes the rows of the sparse matrix
!
! Returns a new matrix in which row `i` of `obj` becomes row `PERM(i)`.
! The matrix `obj` does not change.
!
! If `isValues` is `.FALSE.`, the result holds only the sparsity pattern.
! All its values are 0.
!
! The rows keep their column order.
! If `isDiagStored` is true, `idiag` of the result points to its
! diagonal entries.
!
! Changes:
!
! - 2026-12-06: With `isValues` `.FALSE.`, the values are 0. Before,
!   they were the old values in the wrong places.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/PermuteRow_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/PermuteRow_test_2.F90)
!
! See also: [[obj_permuteColumn]], [[obj_permute]]

INTERFACE PermuteRow
  MODULE FUNCTION obj_permuteRow(obj, PERM, isValues) &
    & RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: PERM(:)
    !! new row index of each row, `SIZE(PERM)` is the number of rows
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isValues
    !! if `.FALSE.`, all values of the result are 0; default `.TRUE.`
    TYPE(CSRMatrix_) :: ans
    !! matrix with permuted rows
  END FUNCTION obj_permuteRow
END INTERFACE PermuteRow

!----------------------------------------------------------------------------
!                                                        PermuteColumn@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-28
! summary: Permutes the columns of the sparse matrix
!
! Returns a new matrix in which column `j` of `obj` becomes column
! `PERM(j)`.
! The matrix `obj` does not change.
!
! If `isValues` is `.FALSE.`, the result holds only the sparsity pattern.
! All its values are 0.
!
! The routine sorts the column indices of each row of the result.
! If `isDiagStored` is true, `idiag` of the result points to its
! diagonal entries.
!
! Changes:
!
! - 2026-12-06: With `isValues` `.FALSE.`, the values are 0. Before,
!   they were the old values in the wrong places.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/PermuteColumn_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/PermuteColumn_test_2.F90)
!
! See also: [[obj_permuteRow]], [[obj_permute]]

INTERFACE PermuteColumn
  MODULE FUNCTION obj_permuteColumn(obj, PERM, isValues) &
    & RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: PERM(:)
    !! new index of each column
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isValues
    !! if `.FALSE.`, all values of the result are 0; default `.TRUE.`
    TYPE(CSRMatrix_) :: ans
    !! matrix with permuted columns
  END FUNCTION obj_permuteColumn
END INTERFACE PermuteColumn

!----------------------------------------------------------------------------
!                                                             Permute@Unary
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-28
! summary: Permutes the rows and columns of the sparse matrix
!
! Returns a permuted copy of `obj`.
! The matrix `obj` does not change.
! The result depends on which permutations you give.
!
! 1. With `rowPERM` and `colPERM`, entry `(i,j)` moves to
!    `(rowPERM(i), colPERM(j))`.
! 2. With only `rowPERM`, the routine permutes the rows.
! 3. With only `colPERM`, the routine permutes the columns.
! 4. With neither, the result is a copy of `obj`.
!
! If `symPERM` is `.TRUE.` and you give only one permutation, the routine
! applies it to both rows and columns.
! The argument `symPERM` has no effect in case 1.
!
! If `isValues` is `.FALSE.`, the result holds only the sparsity pattern.
! All its values are 0.
!
! When the columns move, the routine sorts the column indices of each
! row of the result.
! If `isDiagStored` is true, `idiag` of the result points to its
! diagonal entries.
!
! Changes:
!
! - 2026-12-06: With `isValues` `.FALSE.`, the values are 0. Before,
!   they were the old values in the wrong places.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Permute_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Permute_test_2.F90)
!
! See also: [[obj_permuteRow]], [[obj_permuteColumn]]

INTERFACE Permute
  MODULE FUNCTION obj_permute(obj, rowPERM, colPERM, &
    & isValues, symPERM) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: rowPERM(:)
    !! new index of each row
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: colPERM(:)
    !! new index of each column
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isValues
    !! if `.FALSE.`, all values of the result are 0; default `.TRUE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: symPERM
    !! if `.TRUE.`, one permutation acts on rows and columns; default
    !! `.FALSE.`
    TYPE(CSRMatrix_) :: ans
    !! permuted matrix
  END FUNCTION obj_permute
END INTERFACE Permute

!----------------------------------------------------------------------------
!                                                                    GetSym
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-01-28
! summary: Returns the symmetric part of a matrix in another matrix
!
! Builds a symmetric matrix `symObj` from one triangle of `obj`.
! The argument `from` selects the triangle.
! The matrix `obj` does not change.
!
! @note
! `obj` must be square.
! If `from` is not `"U"`, `"u"`, `"L"` or `"l"`, the routine prints an
! error message and stops the program.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSym_test_1.F90)
!
! See also: [[obj_GetSym2]]

INTERFACE GetSym
  MODULE SUBROUTINE obj_GetSym1(obj, symObj, from)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! square sparse matrix
    TYPE(CSRMatrix_), INTENT(INOUT) :: symObj
    !! symmetric matrix built from `obj`
    CHARACTER(1), INTENT(IN) :: from
    !! `"U"` or `"u"` uses the upper triangle, `"L"` or `"l"` the lower
  END SUBROUTINE obj_GetSym1
END INTERFACE GetSym

!----------------------------------------------------------------------------
!                                                                    GetSym
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-01-28
! summary: Makes a matrix symmetric in place
!
! Replaces `obj` by the symmetric matrix built from one triangle of
! `obj`.
! The argument `from` selects the triangle.
!
! @note
! `obj` must be square.
! If `from` is not `"U"`, `"u"`, `"L"` or `"l"`, the routine prints an
! error message and stops the program.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSym_test_1.F90)
!
! See also: [[obj_GetSym1]]

INTERFACE GetSym
  MODULE SUBROUTINE obj_GetSym2(obj, from)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! square sparse matrix; it holds the symmetric matrix on return
    CHARACTER(1), INTENT(IN) :: from
    !! `"U"` or `"u"` uses the upper triangle, `"L"` or `"l"` the lower
  END SUBROUTINE obj_GetSym2
END INTERFACE GetSym

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------
END MODULE CSRMatrix_UnaryMethods
