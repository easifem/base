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

MODULE CSRMatrix_SparsityMethods
USE BaseType, ONLY: CSRMatrix_
USE BaseType, ONLY: IntVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: SetSparsity

!----------------------------------------------------------------------------
!                                                    SetSparsity@setMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds column indices to the sparsity pattern of one row
!
! Adds the column indices `col` to row `row` of the sparsity pattern.
! The indices may come in any order and may repeat.
! Calling it again for the same row adds more columns to that row.
!
! Each entry of `col` is a node number.
!
! @note
! The pattern is not final until you call `SetSparsity(obj)`.
! That call sorts each row and removes repeated columns.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetSparsity_test_1.F90)
!
! See also: [[CSRMatrix_SparsityMethods:obj_SetSparsity5]]

INTERFACE SetSparsity
  MODULE SUBROUTINE obj_SetSparsity1(obj, row, col)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the matrix
    INTEGER(I4B), INTENT(IN) :: row
    !! row number
    INTEGER(I4B), INTENT(IN) :: col(:)
    !! column indices of `row`, given as node numbers
  END SUBROUTINE obj_SetSparsity1
END INTERFACE SetSparsity

!----------------------------------------------------------------------------
!                                                      SetSparsity@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds column indices to the sparsity pattern of many rows
!
! Adds column indices to the sparsity pattern of every row in `row`.
! `col(i)` holds the columns of `row(i)`.
! The result is the same as calling `SetSparsity(obj, row(i), col(i))`
! for each `i`.
!
! @note
! `row` and `col` must have the same size.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetSparsity_test_2.F90)
!
! See also: [[CSRMatrix_SparsityMethods:obj_SetSparsity1]]

INTERFACE SetSparsity
  MODULE SUBROUTINE obj_SetSparsity2(obj, row, col)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the matrix
    INTEGER(I4B), INTENT(IN) :: row(:)
    !! row numbers
    TYPE(IntVector_), INTENT(IN) :: col(:)
    !! `col(i)` holds the column indices of row `row(i)`
  END SUBROUTINE obj_SetSparsity2
END INTERFACE SetSparsity

!----------------------------------------------------------------------------
!                                                      SetSparsity@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds column indices of one row for two physical variables
!
! Adds the column indices `col` to row `row` of the sparsity pattern.
! The row is a node of physical variable `ivar`.
! The columns are nodes of physical variable `jvar`.
!
! Initiate the matrix with DOF objects (`idof`, `jdof`) that describe
! the physical variables, in the `FMT_DOF` storage format.
!
! @note
! The pattern is not final until you call `SetSparsity(obj)`.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetSparsity_test_3.F90)
!   with one row per call
!
! See also: [[CSRMatrix_SparsityMethods:obj_SetSparsity5]]

INTERFACE SetSparsity
  MODULE SUBROUTINE obj_SetSparsity3(obj, row, col, ivar, jvar)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the matrix
    INTEGER(I4B), INTENT(IN) :: row
    !! node number of the row, in variable `ivar`
    INTEGER(I4B), INTENT(IN) :: col(:)
    !! node numbers of the columns, in variable `jvar`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
  END SUBROUTINE obj_SetSparsity3
END INTERFACE SetSparsity

!----------------------------------------------------------------------------
!                                                      SetSparsity@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds column indices of many rows for two physical variables
!
! Adds column indices to the sparsity pattern of every row in `row`.
! `col(i)` holds the columns of `row(i)`.
! The rows are nodes of physical variable `ivar`.
! The columns are nodes of physical variable `jvar`.
!
! @note
! `row` and `col` must have the same size.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetSparsity_test_3.F90)
!   the second case of the test uses many rows
!
! See also: [[CSRMatrix_SparsityMethods:obj_SetSparsity3]]

INTERFACE SetSparsity
  MODULE SUBROUTINE obj_SetSparsity4(obj, row, col, ivar, jvar)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the matrix
    INTEGER(I4B), INTENT(IN) :: row(:)
    !! node numbers of the rows, in variable `ivar`
    TYPE(IntVector_), INTENT(IN) :: col(:)
    !! `col(i)` holds the node numbers of the columns of `row(i)`,
    !! in variable `jvar`
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
  END SUBROUTINE obj_SetSparsity4
END INTERFACE SetSparsity

!----------------------------------------------------------------------------
!                                                      SetSparsity@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Finishes the sparsity pattern and allocates the values
!
! Builds the final sparsity pattern in CSR format.
! Call it after you add all rows with the other `SetSparsity` forms.
!
! 1. It sorts the columns of each row and removes repeated columns.
! 2. It allocates `obj%A` with one value for each stored entry.
! 3. It locks the pattern.
!
! Sometimes the size of `obj%A` equals the number of stored entries.
! Then each value moves with its column when the routine sorts a row.
! Otherwise the routine resizes `obj%A` and sets all values to zero.
! The old values belong to the old pattern, so they are not kept.
!
! @note
! Do not add rows after this call.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetSparsity_test_1.F90)
! - [test 4](|base|CSRMatrix/examples/SetSparsity_test_4.F90)
!   values stay with their columns
! - [test 5](|base|CSRMatrix/examples/SetSparsity_test_5.F90)
!   values are set to zero when the number of entries changes
!
! See also: [[CSRMatrix_SparsityMethods:obj_SetSparsity1]]

INTERFACE SetSparsity
  MODULE SUBROUTINE obj_SetSparsity5(obj)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the matrix
  END SUBROUTINE obj_SetSparsity5
END INTERFACE SetSparsity

END MODULE CSRMatrix_SparsityMethods
