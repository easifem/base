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

MODULE CSRMatrix_ConstructorMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE Basetype, ONLY: CSRMatrix_, DOF_, CSRSparsity_
IMPLICIT NONE
PRIVATE

PUBLIC :: Initiate
PUBLIC :: Shape
PUBLIC :: Size
PUBLIC :: TotalDimension
PUBLIC :: SetTotalDimension
PUBLIC :: GetNNZ
PUBLIC :: ALLOCATE
PUBLIC :: DEALLOCATE
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: CSRMatrixAPLSB
PUBLIC :: CSRMatrixAPLSBSorted

!----------------------------------------------------------------------------
!                                                  Shape@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the shape of the sparse matrix
!
! Returns the number of rows and the number of columns of `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - array of size 2, `[nrow, ncol]`
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Shape_test_1.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Size]]

INTERFACE Shape
  MODULE PURE FUNCTION obj_Shape(obj) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B) :: ans(2)
    !! `ans(1)` is the number of rows, `ans(2)` is the number of columns
  END FUNCTION obj_Shape
END INTERFACE Shape

!----------------------------------------------------------------------------
!                                                    Size@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the size of the sparse matrix
!
! Returns the number of rows, the number of columns, or their product.
!
! - If `dims` is 1, it returns the number of rows.
! - If `dims` has any other value, it returns the number of columns.
! - If `dims` is absent, it returns `nrow * ncol`.
!
! Returns:
!   ans : INTEGER(I4B) - the requested size
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Size_test_1.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Shape]]

INTERFACE Size
  MODULE PURE FUNCTION obj_Size(obj, dims) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: dims
    !! 1 for rows, any other value for columns; default is `nrow * ncol`
    INTEGER(I4B) :: ans
    !! the requested size
  END FUNCTION obj_Size
END INTERFACE Size

!----------------------------------------------------------------------------
!                                          TotalDimension@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Returns the total dimension (rank) of the matrix
!
! Returns the rank stored in `obj`. A matrix built by `Initiate` has
! rank 2.
!
! Returns:
!   ans : INTEGER(I4B) - the total dimension
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/TotalDimension_test_1.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_SetTotalDimension]]

INTERFACE TotalDimension
  MODULE PURE FUNCTION obj_TotalDimension(obj) RESULT(ans)
    CLASS(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B) :: ans
    !! the total dimension
  END FUNCTION obj_TotalDimension
END INTERFACE TotalDimension

!----------------------------------------------------------------------------
!                                       SetTotalDimension@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-23
! summary: Sets the total dimension (rank) of the matrix
!
! Stores `tDimension` in `obj`. It does not change the data or the
! sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/TotalDimension_test_1.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_TotalDimension]]

INTERFACE SetTotalDimension
  MODULE PURE SUBROUTINE obj_SetTotalDimension(obj, tDimension)
    CLASS(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: tDimension
    !! the total dimension to store
  END SUBROUTINE obj_SetTotalDimension
END INTERFACE SetTotalDimension

!----------------------------------------------------------------------------
!                                                 GetNNZ@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Returns the number of non-zero entries of the matrix
!
! Returns the number of non-zero entries stored in the sparsity pattern
! of `obj`.
!
! Returns:
!   ans : INTEGER(I4B) - number of non-zero entries
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetNNZ_test_1.F90)

INTERFACE GetNNZ
  MODULE PURE FUNCTION obj_GetNNZ(obj) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B) :: ans
    !! number of non-zero entries
  END FUNCTION obj_GetNNZ
END INTERFACE GetNNZ

!----------------------------------------------------------------------------
!                                                Allocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Creates an empty sparse matrix of a given size
!
! Creates a matrix with `dims(1)` rows and `dims(2)` columns.
! The matrix holds no non-zero entries yet.
!
! This is the same as calling `Initiate` with `nrow = dims(1)`,
! `ncol = dims(2)` and no `nnz`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Allocate_test_1.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Initiate1]]

INTERFACE ALLOCATE
  MODULE SUBROUTINE obj_Allocate(obj, dims, matrixProp)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create
    INTEGER(I4B), INTENT(IN) :: dims(2)
    !! `dims(1)` is the number of rows, `dims(2)` is the number of columns
    CHARACTER(*), OPTIONAL, INTENT(IN) :: matrixProp
    !! matrix property, `"SYM"` or `"UNSYM"`; default is `"UNSYM"`
  END SUBROUTINE obj_Allocate
END INTERFACE ALLOCATE

!----------------------------------------------------------------------------
!                                              Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Releases the data of the sparse matrix
!
! Frees the sparsity pattern and the values of `obj`.
! It then resets `obj` to its default state: rank 2, matrix
! property `"UNSYM"` and `csrOwnership = .TRUE.`.
!
! Changes:
!   - 2026-12-08: `csrOwnership` is reset to `.TRUE.`, the default of
!     the type. Before, it was set to `.FALSE.`, easifem/base#1019
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Deallocate_test_1.F90)

INTERFACE DEALLOCATE
  MODULE SUBROUTINE obj_Deallocate(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to release
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Creates a sparse matrix from its number of rows and columns
!
! Creates a `CSRMatrix_` with `nrow` rows and `ncol` columns.
! The routine first releases any earlier content of `obj`.
! The matrix owns its sparsity pattern.
!
! The routine reserves space for `nnz` values, which are not yet set.
! If `nnz` is absent, it reserves no space.
!
! If you pass `idof`, you must also pass `jdof`, and the other way round.
! The number of nodes in `idof` must equal `nrow`.
! The number of nodes in `jdof` must equal `ncol`.
! The routine checks this only in debug builds.
! If you pass neither, each side has one variable with one component.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Initiate_test_1.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Initiate2]],
! [[CSRMatrix_ConstructorMethods:obj_Initiate3]]

INTERFACE Initiate
 MODULE SUBROUTINE obj_Initiate1(obj, ncol, nrow, idof, jdof, matrixProp, nnz)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns in sparse matrix
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows in sparse matrix
    TYPE(DOF_), OPTIONAL, INTENT(IN) :: idof, jdof
    !! degree of freedom objects for the rows (`idof`) and the columns
    !! (`jdof`); they hold the storage format and the variable layout
    CHARACTER(*), OPTIONAL, INTENT(IN) :: matrixProp
    !! matrix property, `"SYM"` or `"UNSYM"`; default is `"UNSYM"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: nnz
    !! number of non-zero entries; default is 0
  END SUBROUTINE obj_Initiate1
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Creates a sparse matrix from an existing sparsity pattern
!
! Creates a `CSRMatrix_` that uses the sparsity pattern `csr`.
! The routine first releases any earlier content of `obj`.
! The matrix takes its number of rows, columns and non-zero entries
! from `csr`.
! The routine reserves space for the values, which are not yet set.
!
! @note
! You must initiate `csr` before you call this routine.
! Otherwise the routine prints an error and stops.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Initiate_test_2.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Initiate1]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate2(obj, csr, matrixProp)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create
    TYPE(CSRSparsity_), INTENT(IN) :: csr
    !! initiated sparsity pattern, copied into `obj`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: matrixProp
    !! matrix property, `"SYM"` or `"UNSYM"`; default is `"UNSYM"`
  END SUBROUTINE obj_Initiate2
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Creates a sparse matrix from the arrays `A`, `IA` and `JA`
!
! Creates a `CSRMatrix_` from the three arrays of the CSR format.
! `A` holds the values, `JA` the column index of each value, and `IA`
! the start of each row in `A` and `JA`.
!
! The number of rows is `SIZE(IA) - 1`.
! The number of non-zero entries is `SIZE(JA)`.
! The routine copies all three arrays.
! It then sorts the column indices of each row, and moves the values
! with them.
!
! The routine first deallocates `obj`. So the old matrix property and
! the old SuperLU data are removed.
!
! @note
! Do not pass arrays of `obj` itself (for example `obj%A`) as `A`,
! `IA` or `JA`, because `obj` is deallocated first.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Initiate_test_3.F90)
! - [test 9](|base|CSRMatrix/examples/Initiate_test_9.F90)
!   reuses a matrix that had the property `"SYM"`
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Initiate1]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate3(obj, A, IA, JA, matrixProp, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create
    REAL(DFP), INTENT(IN) :: A(:)
    !! values, `SIZE(A)` equals `SIZE(JA)`
    INTEGER(I4B), INTENT(IN) :: IA(:)
    !! start position of each row, `SIZE(IA)` is the number of rows plus 1
    INTEGER(I4B), INTENT(IN) :: JA(:)
    !! column index of each value
    CHARACTER(*), OPTIONAL, INTENT(IN) :: matrixProp
    !! matrix property, `"SYM"` or `"UNSYM"`; default `"UNSYM"`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ncol
    !! number of columns in `obj`; default is the number of rows
  END SUBROUTINE obj_Initiate3
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-16
! summary: Creates a sparse matrix as a copy of another one
!
! Copies `obj2` into `obj`.
! The routine first releases any earlier content of `obj`.
! The copy is deep, so a later change of `obj` does not change `obj2`.
! It copies the sparsity pattern, the values and the matrix property.
!
! This routine also defines the assignment `obj = obj2`.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/Initiate_test_4.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Initiate6]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate4(obj, obj2)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create
    TYPE(CSRMatrix_), INTENT(IN) :: obj2
    !! the matrix to copy
  END SUBROUTINE obj_Initiate4
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Initiate4
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Creates a sparse matrix from a block of another one
!
! Creates `obj` from the rows `i1` to `i2` and the columns `j1` to `j2`
! of `obj2`.
! The block has `i2 - i1 + 1` rows and `j2 - j1 + 1` columns.
! Column indices of `obj` start at 1.
! The row DOF of `obj` has one node per row, and the column DOF has
! one node per column.
!
! A diagonal block (`i1 == j1` and `i2 == j2`) gets the matrix property
! of `obj2`. Any other block gets `"UNSYM"`.
!
! Examples
!
! - [test 5](|base|CSRMatrix/examples/Initiate_test_5.F90)
! - [test 8](|base|CSRMatrix/examples/Initiate_test_8.F90)
!   checks the column DOF and the matrix property
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Initiate4]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate5(obj, obj2, i1, i2, j1, j2)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create, holding the block
    TYPE(CSRMatrix_), INTENT(IN) :: obj2
    !! the matrix that holds the block
    INTEGER(I4B), INTENT(IN) :: i1, i2
    !! first and last row of the block
    INTEGER(I4B), INTENT(IN) :: j1, j2
    !! first and last column of the block
  END SUBROUTINE obj_Initiate5
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-14
! summary: Creates a sparse matrix as a copy of another one (deprecated)
!
! Copies `obj2` into `obj`.
! Do not use this routine in new code.
! It does the same as [[CSRMatrix_ConstructorMethods:obj_Initiate4]].
!
! @note
! The routine ignores `hardCopy`. The copy is always deep.
! @endnote
!
! Examples
!
! - [test 6](|base|CSRMatrix/examples/Initiate_test_6.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_Initiate4]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate6(obj, obj2, hardCopy)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create
    TYPE(CSRMatrix_), INTENT(IN) :: obj2
    !! the matrix to copy
    LOGICAL(LGT), INTENT(IN) :: hardCopy
    !! not used
  END SUBROUTINE obj_Initiate6
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary: Creates a sparse matrix as the sum `obj1 + scale * obj2`
!
! Creates `obj` with the value `obj1 + scale * obj2`.
! The number of rows is that of `obj1`.
! The number of columns is that of `obj2`.
! The rows take the degree of freedom layout of `obj1`. The columns
! take the layout of `obj2`.
!
! If `isSorted` is true, the routine assumes that the column indices
! in each row of `obj1` and `obj2` are in increasing order. This
! selects a faster algorithm. By default `isSorted` is false.
!
! In both cases the routine then sorts the column indices in each row
! of `obj` and locks the sparsity pattern, as the routine that takes
! `IA`, `JA` and `A` does.
!
! If an error occurs, the routine prints a message and returns.
!
! @note
! `obj1` and `obj2` must have the same shape. A debug build checks it.
! @endnote
!
! Changes:
!   - 2026-12-08: the pattern of `obj` is sorted and locked. The
!     columns take the layout of `obj2`. Before, the pattern was not
!     locked and the column layout came from `obj1`, easifem/base#1019
!
! Examples
!
! - [test 7](|base|CSRMatrix/examples/Initiate_test_7.F90)
! - [test 10](|base|CSRMatrix/examples/Initiate_test_10.F90)
!   the pattern of the sum is sorted and locked
!
! See also: [[CSRMatrix_ConstructorMethods:obj_aplsb]],
! [[CSRMatrix_ConstructorMethods:obj_aplsb_sorted]]

INTERFACE Initiate
  MODULE SUBROUTINE obj_Initiate7(obj, obj1, obj2, scale, isSorted)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix to create
    TYPE(CSRMatrix_), INTENT(IN) :: obj1
    !! the first matrix
    TYPE(CSRMatrix_), INTENT(IN) :: obj2
    !! the second matrix
    REAL(DFP), INTENT(IN) :: scale
    !! factor that multiplies `obj2`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSorted
    !! true if each row has its column indices in order; default is false
  END SUBROUTINE obj_Initiate7
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary: Adds two CSR matrices given as arrays, `C = A + s * B`
!
! Computes `C = A + s * B` for matrices in the CSR format.
! The column indices in each row of `A` and `B` can be in any order.
! In each row of `C`, the entries of `A` come first.
! The new columns of `B` follow.
!
! If `C` needs more than `nzmax` entries, the routine stops.
! It then sets `ierr` to the row where this happened.
! Otherwise `ierr` is 0.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixAPLSB_test_1.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_aplsb_sorted]]

INTERFACE CSRMatrixAPLSB
  MODULE SUBROUTINE obj_aplsb(nrow, ncol, a, ja, ia, s, b, jb, ib, c,  &
    & jc, ic, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`, `B` and `C`
    REAL(DFP), INTENT(IN) :: a(:)
    !! values of `A`
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each value of `A`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row of `A`, `SIZE(ia)` is `nrow + 1`
    REAL(DFP), INTENT(IN) :: s
    !! factor that multiplies `B`
    REAL(DFP), INTENT(IN) :: b(:)
    !! values of `B`
    INTEGER(I4B), INTENT(IN) :: jb(:)
    !! column index of each value of `B`
    INTEGER(I4B), INTENT(IN) :: ib(:)
    !! start of each row of `B`, `SIZE(ib)` is `nrow + 1`
    REAL(DFP), INTENT(INOUT) :: c(:)
    !! values of `C`, `SIZE(c)` must be at least `nzmax`
    INTEGER(I4B), INTENT(INOUT) :: jc(:)
    !! column index of each value of `C`, `SIZE(jc)` must be at
    !! least `nzmax`
    INTEGER(I4B), INTENT(INOUT) :: ic(:)
    !! start of each row of `C`, `SIZE(ic)` is `nrow + 1`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! maximum number of non-zero entries in `C`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success, otherwise the row where `C` ran out of space
  END SUBROUTINE obj_aplsb
END INTERFACE CSRMatrixAPLSB

!----------------------------------------------------------------------------
!                                                           Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-16
! summary: Adds two CSR matrices with sorted rows, `C = A + s * B`
!
! Computes `C = A + s * B` for matrices in the CSR format.
! The column indices in each row of `A` and `B` must be in increasing
! order.
! The column indices in each row of `C` are then also in increasing
! order.
!
! If `C` needs more than `nzmax` entries, the routine stops.
! It then sets `ierr` to the row where this happened.
! Otherwise `ierr` is 0.
! The routine never writes past entry `nzmax` of `c` and `jc`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/CSRMatrixAPLSBSorted_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/CSRMatrixAPLSBSorted_test_2.F90)
!
! See also: [[CSRMatrix_ConstructorMethods:obj_aplsb]]

INTERFACE CSRMatrixAPLSBSorted
  MODULE SUBROUTINE obj_aplsb_sorted(nrow, ncol, a, ja, ia, s, b, jb, ib,  &
    & c, jc, ic, nzmax, ierr)
    INTEGER(I4B), INTENT(IN) :: nrow
    !! number of rows of `A`, `B` and `C`
    INTEGER(I4B), INTENT(IN) :: ncol
    !! number of columns of `A`, `B` and `C`
    REAL(DFP), INTENT(IN) :: a(:)
    !! values of `A`
    INTEGER(I4B), INTENT(IN) :: ja(:)
    !! column index of each value of `A`
    INTEGER(I4B), INTENT(IN) :: ia(:)
    !! start of each row of `A`, `SIZE(ia)` is `nrow + 1`
    REAL(DFP), INTENT(IN) :: s
    !! factor that multiplies `B`
    REAL(DFP), INTENT(IN) :: b(:)
    !! values of `B`
    INTEGER(I4B), INTENT(IN) :: jb(:)
    !! column index of each value of `B`
    INTEGER(I4B), INTENT(IN) :: ib(:)
    !! start of each row of `B`, `SIZE(ib)` is `nrow + 1`
    REAL(DFP), INTENT(INOUT) :: c(:)
    !! values of `C`, `SIZE(c)` must be at least `nzmax`
    INTEGER(I4B), INTENT(INOUT) :: jc(:)
    !! column index of each value of `C`, `SIZE(jc)` must be at
    !! least `nzmax`
    INTEGER(I4B), INTENT(INOUT) :: ic(:)
    !! start of each row of `C`, `SIZE(ic)` is `nrow + 1`
    INTEGER(I4B), INTENT(IN) :: nzmax
    !! maximum number of non-zero entries in `C`
    INTEGER(I4B), INTENT(OUT) :: ierr
    !! 0 on success, otherwise the row where `C` ran out of space
  END SUBROUTINE obj_aplsb_sorted
END INTERFACE CSRMatrixAPLSBSorted

END MODULE CSRMatrix_ConstructorMethods
