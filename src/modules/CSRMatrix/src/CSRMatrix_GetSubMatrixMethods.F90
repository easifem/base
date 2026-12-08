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

MODULE CSRMatrix_GetSubMatrixMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE

PRIVATE
PUBLIC :: GetSubMatrix
PUBLIC :: GetSubMatrix_
PUBLIC :: GetSubMatrixNNZ

!----------------------------------------------------------------------------
!                                                 GetSubMatrixNNZ@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Counts the stored entries of a matrix in the selected columns
!
! Counts the stored entries of `obj` that lie in the columns listed in
! `cols`. The count is the number of nonzeros of the submatrix.
!
! The routine also marks the selected columns in `selectCol`. It sets
! `selectCol(j)` to `.TRUE.` if `j` is in `cols`, and to `.FALSE.`
! otherwise.
!
! @note
! `selectCol` must already have at least `SIZE(obj, 2)` elements. The
! routine does not allocate it. Each entry of `cols` must be in
! `1:SIZE(obj, 2)`. In debug mode the routine checks both rules and
! stops with an error if one fails.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSubMatrixNNZ_test_1.F90)
!
! See also: [[obj_GetSubMatrix_1]]

INTERFACE
  MODULE SUBROUTINE obj_GetSubMatrixNNZ(obj, cols, selectCol, ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: cols(:)
    !! indices of the columns to extract, each in `1:SIZE(obj, 2)`
    LOGICAL(LGT), INTENT(INOUT) :: selectCol(:)
    !! column flags, at least `SIZE(obj, 2)` long
    !! on return, `.TRUE.` for the columns in `cols`
    INTEGER(I4B), INTENT(OUT) :: ans
    !! number of stored entries of `obj` in the selected columns
  END SUBROUTINE obj_GetSubMatrixNNZ
END INTERFACE

INTERFACE GetSubMatrixNNZ
  MODULE PROCEDURE obj_GetSubMatrixNNZ
END INTERFACE GetSubMatrixNNZ

!----------------------------------------------------------------------------
!                                                    GetSubMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Extracts the entries of selected columns, using work arrays
!
! Extracts the entries of `obj` that lie in the columns listed in `cols`.
! The result goes to `submat`.
!
! `submat` has the same number of rows and columns as `obj`. It keeps
! only the entries in the selected columns.
!
! The routine also returns `subIndices`. Entry `k` of `subIndices` is the
! position in the value array of `obj` of the `k`-th entry of `submat`.
! Use it later to refresh the values of `submat`.
!
! This version does not allocate `selectCol` and `subIndices`. The
! caller provides them.
!
! @note
! `selectCol` needs at least `SIZE(obj, 2)` elements. `subIndices` needs
! at least as many elements as `submat` has entries. Get that number from
! [[obj_GetSubMatrixNNZ]]. In debug mode the routine checks both sizes
! and the range of `cols`, and stops with an error if a check fails.
! @endnote
!
! On return, `tsize` is the number of entries of `submat`. This is the
! number of entries written to `subIndices`.
!
! `submat` is a finished matrix. Its sparsity pattern is locked, and
! `isSorted` is copied from `obj`. The diagonal positions are not
! stored, so they are found on demand.
!
! `submat` gets the `matrixProp` of `obj` when all columns are
! selected. Otherwise it is `"UNSYM"`, because dropping columns breaks
! the symmetry.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSubMatrix__test_1.F90)
! - [test 2](|base|CSRMatrix/examples/GetSubMatrix__test_2.F90)
! - [test 3](|base|CSRMatrix/examples/GetSubMatrix_test_3.F90)
!   checks the flags and `matrixProp` of `submat`
!
! See also: [[obj_GetSubMatrix1]], [[obj_GetSubMatrixNNZ]]

INTERFACE
  MODULE SUBROUTINE obj_GetSubMatrix_1( &
    obj, cols, submat, subIndices, selectCol, tsize)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: cols(:)
    !! indices of the columns to extract, each in `1:SIZE(obj, 2)`
    TYPE(CSRMatrix_), INTENT(INOUT) :: submat
    !! the submatrix, initiated by the routine
    INTEGER(I4B), INTENT(INOUT) :: subIndices(:)
    !! positions of the entries of `submat` in the values of `obj`
    !! at least as long as the number of entries of `submat`
    LOGICAL(LGT), INTENT(INOUT) :: selectCol(:)
    !! column flags, at least `SIZE(obj, 2)` long
    !! on return, `.TRUE.` for the columns in `cols`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries of `submat`, written to `subIndices`
  END SUBROUTINE obj_GetSubMatrix_1
END INTERFACE

INTERFACE GetSubMatrix_
  MODULE PROCEDURE obj_GetSubMatrix_1
END INTERFACE GetSubMatrix_

!----------------------------------------------------------------------------
!                                                    GetSubMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Extracts the entries of selected columns into a new submatrix
!
! Extracts the entries of `obj` that lie in the columns listed in `cols`.
! The result goes to `submat`.
!
! `submat` has the same number of rows and columns as `obj`. It keeps
! only the entries in the selected columns.
!
! The routine also returns `subIndices`. Entry `k` of `subIndices` is the
! position in the value array of `obj` of the `k`-th entry of `submat`.
! Pass `subIndices` to the second form of `GetSubMatrix` to refresh the
! values of `submat` after `obj` changes.
!
! The routine allocates `subIndices` and its own work arrays.
!
! `submat` is a finished matrix. Its sparsity pattern is locked, and
! `isSorted` is copied from `obj`. It gets the `matrixProp` of `obj`
! when all columns are selected, and `"UNSYM"` otherwise.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSubMatrix_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/GetSubMatrix_test_2.F90)
!   refreshes the values of `submat` afterwards
! - [test 3](|base|CSRMatrix/examples/GetSubMatrix_test_3.F90)
!   checks the flags and `matrixProp` of `submat`
!
! See also: [[obj_GetSubMatrix2]], [[obj_GetSubMatrix_1]]

INTERFACE
  MODULE SUBROUTINE obj_GetSubMatrix1(obj, cols, submat, subIndices)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: cols(:)
    !! indices of the columns to extract, each in `1:SIZE(obj, 2)`
    TYPE(CSRMatrix_), INTENT(INOUT) :: submat
    !! the submatrix, initiated by the routine
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: subIndices(:)
    !! positions of the entries of `submat` in the values of `obj`
    !! allocated by the routine
  END SUBROUTINE obj_GetSubMatrix1
END INTERFACE

INTERFACE GetSubMatrix
  MODULE PROCEDURE obj_GetSubMatrix1
END INTERFACE GetSubMatrix

!----------------------------------------------------------------------------
!                                                    GetSubMatrix@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Refreshes the values of a submatrix from the parent matrix
!
! Copies the values of `obj` at the positions in `subIndices` into the
! value array of `submat`. The pattern of `submat` does not change.
!
! Use it when the values of `obj` change after you built `submat`.
! Build `submat` and `subIndices` first with the first form of
! `GetSubMatrix`.
!
! @note
! `SIZE(submat%A)` must equal `SIZE(subIndices)`. The routine checks
! this only in debug builds.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetSubMatrix_test_2.F90)
!
! See also: [[obj_GetSubMatrix1]]

INTERFACE
  MODULE SUBROUTINE obj_GetSubMatrix2(obj, subIndices, submat)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: subIndices(:)
    !! positions of the entries of `submat` in the values of `obj`
    !! as returned by the first form of `GetSubMatrix`
    TYPE(CSRMatrix_), INTENT(INOUT) :: submat
    !! the submatrix, its values are overwritten
  END SUBROUTINE obj_GetSubMatrix2
END INTERFACE

INTERFACE GetSubMatrix
  MODULE PROCEDURE obj_GetSubMatrix2
END INTERFACE GetSubMatrix

INTERFACE GetSubMatrix_
  MODULE PROCEDURE obj_GetSubMatrix2
END INTERFACE GetSubMatrix_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_GetSubMatrixMethods
