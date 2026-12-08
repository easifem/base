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

MODULE CSRMatrix_SetRowMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets the stored entries of one row from a vector of columns
!
! Sets the stored entries of row `irow` of the sparse matrix.
! The entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
! The routine ignores columns that are not stored in the row.
!
! @note
! `VALUE` must have at least `obj%csr%ncol` entries, and `irow` must be
! in `1:obj%csr%nrow`. In debug mode the routine checks both rules. If
! one fails, it prints an error message and returns without a change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetRow_test_1.F90)

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow1(obj, irow, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow1
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets the stored entries of several rows from a vector of columns
!
! Sets the stored entries of each row listed in `irow`.
! In every row, the entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
! The routine ignores columns that are not stored in a row.
!
! @note
! `VALUE` must have at least `obj%csr%ncol` entries, and every entry of
! `irow` must be in `1:obj%csr%nrow`. In debug mode the routine checks
! both rules. If one fails, it prints an error message and returns
! without a change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetRow_test_1.F90)
!
! See also: [[csrMat_setRow1]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow1b(obj, irow, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow(:)
    !! row numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow1b
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one row, chosen by node number and degree of freedom
!
! Sets the stored entries of the row that belongs to degree of freedom
! `idof` of node `nodenum`.
! The row number comes from the dof map `obj%csr%idof`.
! The entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetRow_test_2.F90)
!
! See also: [[csrMat_setRow1]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow2(obj, nodenum, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow2
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets every stored entry of one row to a single value
!
! Sets all stored entries of row `irow` to `VALUE`.
! The sparsity pattern does not change.
!
! @note
! `irow` must be in `1:obj%csr%nrow`. In debug mode the routine checks
! it. If the check fails, it prints an error message and returns
! without a change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetRow_test_1.F90)

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow3(obj, irow, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of the row
  END SUBROUTINE csrMat_setRow3
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets every stored entry of several rows to a single value
!
! Sets all stored entries of each row listed in `irow` to `VALUE`.
! The sparsity pattern does not change.
!
! @note
! Every entry of `irow` must be in `1:obj%csr%nrow`. In debug mode the
! routine checks this. If the check fails, it prints an error message
! and returns without a change.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetRow_test_1.F90)
!
! See also: [[csrMat_setRow3]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow3b(obj, irow, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow(:)
    !! row numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of the rows
  END SUBROUTINE csrMat_setRow3b
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one row, chosen by node and dof, to a single value
!
! Sets all stored entries of the row that belongs to degree of freedom
! `idof` of node `nodenum` to `VALUE`.
! The row number comes from the dof map `obj%csr%idof`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetRow_test_2.F90)
!
! See also: [[csrMat_setRow3]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow4(obj, nodenum, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of the row
  END SUBROUTINE csrMat_setRow4
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one row, chosen by node, variable and dof, to one value
!
! Sets all stored entries of one row to `VALUE`.
! The row belongs to degree of freedom `idof` of physical variable
! `ivar` at node `nodenum`.
! The row number comes from the dof map `obj%csr%idof`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetRow_test_2.F90)
!
! See also: [[csrMat_setRow3]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow5(obj, nodenum, ivar, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number of the variable
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of the row
  END SUBROUTINE csrMat_setRow5
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one row, chosen by node, variable and dof, from a vector
!
! Sets the stored entries of one row from `VALUE`.
! The row belongs to degree of freedom `idof` of physical variable
! `ivar` at node `nodenum`.
! The row number comes from the dof map `obj%csr%idof`.
! The entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetRow_test_2.F90)
!
! See also: [[csrMat_setRow1]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow6(obj, nodenum, ivar, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number of the variable
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow6
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one row, chosen by node and components, to a single value
!
! Sets all stored entries of one row to `VALUE`.
! The row belongs to the space component `spacecompo` and the time
! component `timecompo` of physical variable `ivar` at node `nodenum`.
! The row number comes from the dof map `obj%csr%idof`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetRow_test_3.F90)
!
! See also: [[csrMat_setRow3]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow7(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of the row
  END SUBROUTINE csrMat_setRow7
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one row, chosen by node and components, from a vector
!
! Sets the stored entries of one row from `VALUE`.
! The row belongs to the space component `spacecompo` and the time
! component `timecompo` of physical variable `ivar` at node `nodenum`.
! The row number comes from the dof map `obj%csr%idof`.
! The entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetRow_test_3.F90)
!
! See also: [[csrMat_setRow1]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow8(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow8
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by node and time components to one value
!
! Sets all stored entries of several rows to `VALUE`.
! The rows belong to space component `spacecompo` of physical variable
! `ivar` at node `nodenum`.
! Each time component in `timecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow3]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow9(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time component numbers, one row for each
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of each row
  END SUBROUTINE csrMat_setRow9
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by node and time components from a vector
!
! Sets the stored entries of several rows from `VALUE`.
! The rows belong to space component `spacecompo` of physical variable
! `ivar` at node `nodenum`.
! Each time component in `timecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! In every row, the entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow1b]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow10(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time component numbers, one row for each
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow10
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by node and space components to one value
!
! Sets all stored entries of several rows to `VALUE`.
! The rows belong to time component `timecompo` of physical variable
! `ivar` at node `nodenum`.
! Each space component in `spacecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow3b]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow11(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers, one row for each
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of each row
  END SUBROUTINE csrMat_setRow11
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by node and space components from a vector
!
! Sets the stored entries of several rows from `VALUE`.
! The rows belong to time component `timecompo` of physical variable
! `ivar` at node `nodenum`.
! Each space component in `spacecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! In every row, the entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow1b]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow12(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers, one row for each
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow12
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by nodes and time components to one value
!
! Sets all stored entries of several rows to `VALUE`.
! The rows belong to space component `spacecompo` of physical variable
! `ivar`.
! Each pair of a node in `nodenum` and a time component in
! `timecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow3b]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow13(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time component numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of each row
  END SUBROUTINE csrMat_setRow13
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by nodes and time components from a vector
!
! Sets the stored entries of several rows from `VALUE`.
! The rows belong to space component `spacecompo` of physical variable
! `ivar`.
! Each pair of a node in `nodenum` and a time component in
! `timecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! In every row, the entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow1b]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow14(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component number
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time component numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow14
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by nodes and space components to one value
!
! Sets all stored entries of several rows to `VALUE`.
! The rows belong to time component `timecompo` of physical variable
! `ivar`.
! Each pair of a node in `nodenum` and a space component in
! `spacecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow3b]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow15(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value given to every stored entry of each row
  END SUBROUTINE csrMat_setRow15
END INTERFACE SetRow

!----------------------------------------------------------------------------
!                                                          setRow@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets rows chosen by nodes and space components from a vector
!
! Sets the stored entries of several rows from `VALUE`.
! The rows belong to time component `timecompo` of physical variable
! `ivar`.
! Each pair of a node in `nodenum` and a space component in
! `spacecompo` gives one row.
! The row numbers come from the dof map `obj%csr%idof`.
! In every row, the entry in column `j` receives the value `VALUE(j)`.
! The sparsity pattern does not change.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetRow_test_4.F90)
!
! See also: [[csrMat_setRow1b]]

INTERFACE SetRow
  MODULE SUBROUTINE csrMat_setRow16(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values by column, `SIZE(VALUE) >= obj%csr%ncol`
  END SUBROUTINE csrMat_setRow16
END INTERFACE SetRow

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_SetRowMethods
