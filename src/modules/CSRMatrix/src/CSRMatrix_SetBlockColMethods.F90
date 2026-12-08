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

MODULE CSRMatrix_SetBlockColMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: SetBlockColumn

!----------------------------------------------------------------------------
!                                                  setBlockColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one column in the rows of a variable block to a scalar
!
! Sets every stored entry of column `icolumn` to `VALUE`. The routine
! changes only the rows of the variable `ivar`.
!
! Entries outside the sparsity pattern are not created.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Debug builds check that `icolumn` and `ivar` are in range and the
! storage format. On a failed check they write an error message to
! `stderr` and return without a change.
!
! Changes:
!
! - The debug checks test both bounds and write to `stderr`
!   (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetBlockColumn_test_1.F90)
!
! See also: [[csrMat_setBlockColumn2]], [[csrMat_setBlockColumn3]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockColumn1(obj, ivar, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: icolumn
    !! global column number
    REAL(DFP), INTENT(IN) :: VALUE
    !! value written to the entries
  END SUBROUTINE csrMat_setBlockColumn1
END INTERFACE

INTERFACE setBlockColumn
  MODULE PROCEDURE csrMat_setBlockColumn1
END INTERFACE setBlockColumn

!----------------------------------------------------------------------------
!                                                  setBlockColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets one column in the rows of a variable block to a vector
!
! Sets the stored entries of column `icolumn` from `VALUE`. The routine
! changes only the rows of the variable `ivar`.
!
! The entry in row `ii` gets `VALUE(ii)`. The index `ii` is the global
! row number, not the position inside the block. So `SIZE(VALUE)`
! must be at least the number of rows of the matrix. In debug mode a
! shorter `VALUE` gives an error.
!
! Entries outside the sparsity pattern are not created.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Debug builds also check that `icolumn` and `ivar` are in range and
! the storage format. On a failed check they write an error message to
! `stderr` and return without a change.
!
! Changes:
!
! - The debug checks test both bounds and write to `stderr`
!   (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetBlockColumn_test_1.F90)
!   with a vector value
! - [test 4](|base|CSRMatrix/examples/SetBlockColumn_test_4.F90)
!   on a matrix with more columns than rows
!
! See also: [[csrMat_setBlockColumn1]], [[csrMat_setBlockColumn4]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockColumn2(obj, ivar, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: icolumn
    !! global column number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values indexed by global row number, size at least the number
    !! of rows of the matrix
  END SUBROUTINE csrMat_setBlockColumn2
END INTERFACE

INTERFACE setBlockColumn
  MODULE PROCEDURE csrMat_setBlockColumn2
END INTERFACE setBlockColumn

!----------------------------------------------------------------------------
!                                                  setBlockColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column given by node and DOF to a scalar
!
! Finds the global column of degree of freedom `idof` of variable `jvar`
! at node `nodenum`. Then sets every stored entry of that column to
! `VALUE` in the rows of variable `ivar`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetBlockColumn_test_2.F90)
!
! See also: [[csrMat_setBlockColumn1]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockColumn3(obj, ivar, jvar, nodenum, idof, &
    & VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable that selects the column
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number of `jvar`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value written to the entries
  END SUBROUTINE csrMat_setBlockColumn3
END INTERFACE

INTERFACE setBlockColumn
  MODULE PROCEDURE csrMat_setBlockColumn3
END INTERFACE setBlockColumn

!----------------------------------------------------------------------------
!                                                   setBlockColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column given by node and DOF to a vector
!
! Finds the global column of degree of freedom `idof` of variable `jvar`
! at node `nodenum`. Then sets the stored entries of that column from
! `VALUE` in the rows of variable `ivar`.
!
! The entry in row `ii` gets `VALUE(ii)`. The index `ii` is the global
! row number. `SIZE(VALUE)` must be at least the number of rows of the
! matrix.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetBlockColumn_test_2.F90)
!   shows the scalar and the vector forms
!
! See also: [[csrMat_setBlockColumn2]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockColumn4(obj, ivar, jvar, nodenum, idof, &
    & VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable that selects the column
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number of `jvar`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values indexed by global row number
  END SUBROUTINE csrMat_setBlockColumn4
END INTERFACE

INTERFACE setBlockColumn
  MODULE PROCEDURE csrMat_setBlockColumn4
END INTERFACE setBlockColumn

!----------------------------------------------------------------------------
!                                                  setBlockColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column given by space-time components to a scalar
!
! Finds the global column of variable `jvar` at node `nodenum` for the
! space component `spacecompo` and time component `timecompo`. Then sets
! every stored entry of that column to `VALUE` in the rows of variable
! `ivar`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetBlockColumn_test_3.F90)
!
! See also: [[csrMat_setBlockColumn1]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockColumn5(obj, ivar, jvar, nodenum,  &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable that selects the column
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the column
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `jvar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `jvar`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value written to the entries
  END SUBROUTINE csrMat_setBlockColumn5
END INTERFACE

INTERFACE setBlockColumn
  MODULE PROCEDURE csrMat_setBlockColumn5
END INTERFACE setBlockColumn

!----------------------------------------------------------------------------
!                                                 setBlockColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column given by space-time components to a vector
!
! Finds the global column of variable `jvar` at node `nodenum` for the
! space component `spacecompo` and time component `timecompo`. Then sets
! the stored entries of that column from `VALUE` in the rows of variable
! `ivar`.
!
! The entry in row `ii` gets `VALUE(ii)`. The index `ii` is the global
! row number. `SIZE(VALUE)` must be at least the number of rows of the
! matrix.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetBlockColumn_test_3.F90)
!   shows the scalar and the vector forms
!
! See also: [[csrMat_setBlockColumn2]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockColumn6(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable that selects the column
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the column
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `jvar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `jvar`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values indexed by global row number
  END SUBROUTINE csrMat_setBlockColumn6
END INTERFACE

INTERFACE setBlockColumn
  MODULE PROCEDURE csrMat_setBlockColumn6
END INTERFACE setBlockColumn

END MODULE CSRMatrix_SetBlockColMethods
