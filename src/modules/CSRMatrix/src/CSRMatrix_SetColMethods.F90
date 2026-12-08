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

MODULE CSRMatrix_SetColMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE
PUBLIC :: SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column of a sparse matrix from a vector
!
! Sets the entries of column `icolumn` from the vector `VALUE`.
! Row `i` gets `VALUE(i)`.
!
! Only stored entries change. A row that does not store the column
! stays unchanged. The routine adds no new entry.
!
! Debug builds check `SIZE(VALUE)` and both bounds of `icolumn`, one
! at a time. On a failed check they write an error message to `stderr`
! and return without a change.
!
! Changes:
!
! - Separate debug checks with their own messages, on `stderr`
!   (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetColumn_test_1.F90)
!
! See also: [[csrMat_setColumn1b]], [[csrMat_setColumn3]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn1(obj, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: icolumn
    !! column number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn1
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns of a sparse matrix from a vector
!
! Sets the entries of every column listed in `icolumn` from the vector
! `VALUE`. In each of these columns, row `i` gets `VALUE(i)`.
!
! Only stored entries change. A row that does not store a column
! stays unchanged. The routine adds no new entry.
!
! Debug builds check `SIZE(VALUE)` and both bounds of each entry of
! `icolumn`. On a failed check they write an error message to `stderr`
! and return without a change.
!
! Changes:
!
! - New debug checks (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetColumn_test_1.F90)
!
! See also: [[csrMat_setColumn1]], [[csrMat_setColumn3b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn1b(obj, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: icolumn(:)
    !! column numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn1b
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column from a vector, given a node and a DOF
!
! Sets one column of a sparse matrix from the vector `VALUE`.
! The column belongs to node `nodenum` and degree of freedom `idof`.
! The routine reads the column number from the column DOF map of
! `obj`. The column number depends on the storage format of that map.
!
! Row `i` gets `VALUE(i)`. Only stored entries change.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetColumn_test_2.F90)
!
! See also: [[csrMat_setColumn1]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn2(obj, nodenum, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn2
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column of a sparse matrix to a scalar
!
! Sets every stored entry of column `icolumn` to `VALUE`.
!
! A row that does not store the column stays unchanged. The routine
! adds no new entry.
!
! Debug builds check both bounds of `icolumn`. On a failed check they
! write an error message to `stderr` and return without a change.
!
! Changes:
!
! - New debug check; the search in a row stops at the first match
!   (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetColumn_test_1.F90)
!
! See also: [[csrMat_setColumn1]], [[csrMat_setColumn3b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn3(obj, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: icolumn
    !! column number
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar written to every stored entry of the column
  END SUBROUTINE csrMat_setColumn3
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns of a sparse matrix to a scalar
!
! Sets every stored entry of each column listed in `icolumn` to `VALUE`.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Debug builds check both bounds of each entry of `icolumn`. On a
! failed check they write an error message to `stderr` and return
! without a change.
!
! Changes:
!
! - New debug checks (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetColumn_test_1.F90)
!
! See also: [[csrMat_setColumn3]], [[csrMat_setColumn1b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn3b(obj, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: icolumn(:)
    !! column numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar written to every stored entry of the columns
  END SUBROUTINE csrMat_setColumn3b
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column to a scalar, given a node and a DOF
!
! Sets every stored entry of one column to `VALUE`.
! The column belongs to node `nodenum` and degree of freedom `idof`.
! The routine reads the column number from the column DOF map of
! `obj`. The column number depends on the storage format of that map.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetColumn_test_2.F90)
!
! See also: [[csrMat_setColumn3]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn4(obj, nodenum, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar written to every stored entry of the column
  END SUBROUTINE csrMat_setColumn4
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column to a scalar, given a node, a variable and a DOF
!
! Sets every stored entry of one column to `VALUE`.
! The column belongs to node `nodenum`, physical variable `ivar` and
! local degree of freedom `idof`.
! The routine reads the column number from the column DOF map of
! `obj`.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetColumn_test_2.F90)
!
! See also: [[csrMat_setColumn3]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn5(obj, nodenum, ivar, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number of the variable `ivar`
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar written to every stored entry of the column
  END SUBROUTINE csrMat_setColumn5
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column from a vector, given a node, a variable and a DOF
!
! Sets one column of a sparse matrix from the vector `VALUE`.
! The column belongs to node `nodenum`, physical variable `ivar` and
! local degree of freedom `idof`.
! The routine reads the column number from the column DOF map of
! `obj`.
!
! Row `i` gets `VALUE(i)`. Only stored entries change.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetColumn_test_2.F90)
!
! See also: [[csrMat_setColumn1]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn6(obj, nodenum, ivar, idof, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom number of the variable `ivar`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn6
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column to a scalar, given a node, variable, components
!
! Sets every stored entry of one column to `VALUE`.
! The column belongs to node `nodenum`, physical variable `ivar`,
! space component `spacecompo` and time component `timecompo`.
! The routine reads the column number from the column DOF map of
! `obj`.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetColumn_test_3.F90)
!
! See also: [[csrMat_setColumn3]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn7(obj, nodenum, ivar, &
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
    !! scalar written to every stored entry of the column
  END SUBROUTINE csrMat_setColumn7
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets a column from a vector, given a node, variable, components
!
! Sets one column of a sparse matrix from the vector `VALUE`.
! The column belongs to node `nodenum`, physical variable `ivar`,
! space component `spacecompo` and time component `timecompo`.
! The routine reads the column number from the column DOF map of
! `obj`.
!
! Row `i` gets `VALUE(i)`. Only stored entries change.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetColumn_test_3.F90)
!
! See also: [[csrMat_setColumn1]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn8(obj, nodenum, ivar, &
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
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn8
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns to a scalar, given several time components
!
! Sets every stored entry of several columns to `VALUE`.
! The columns belong to node `nodenum`, physical variable `ivar`,
! space component `spacecompo` and the time components in `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. Each entry of `timecompo` gives one column.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetColumn_test_3.F90)
!
! See also: [[csrMat_setColumn3b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn9(obj, nodenum, ivar, &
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
    !! time component numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar written to every stored entry of the columns
  END SUBROUTINE csrMat_setColumn9
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                       setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns from a vector, given several time components
!
! Sets several columns of a sparse matrix from the vector `VALUE`.
! In each of these columns, row `i` gets `VALUE(i)`.
! The columns belong to node `nodenum`, physical variable `ivar`,
! space component `spacecompo` and the time components in `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. Each entry of `timecompo` gives one column.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetColumn_test_3.F90)
!
! See also: [[csrMat_setColumn1b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn10(obj, nodenum, ivar, &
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
    !! time component numbers
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn10
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                      setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns to a scalar, given several space components
!
! Sets every stored entry of several columns to `VALUE`.
! The columns belong to node `nodenum`, physical variable `ivar`,
! the space components in `spacecompo` and time component `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. Each entry of `spacecompo` gives one column.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetColumn_test_3.F90)
!
! See also: [[csrMat_setColumn3b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn11(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar written to every stored entry of the columns
  END SUBROUTINE csrMat_setColumn11
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                   setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns from a vector, given several space components
!
! Sets several columns of a sparse matrix from the vector `VALUE`.
! In each of these columns, row `i` gets `VALUE(i)`.
! The columns belong to node `nodenum`, physical variable `ivar`,
! the space components in `spacecompo` and time component `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. Each entry of `spacecompo` gives one column.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetColumn_test_3.F90)
!
! See also: [[csrMat_setColumn1b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn12(obj, nodenum, ivar, &
    & spacecompo, timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space component numbers
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component number
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn12
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                      setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns to a scalar, given nodes and time components
!
! Sets every stored entry of several columns to `VALUE`.
! The columns belong to the nodes in `nodenum`, physical variable `ivar`,
! space component `spacecompo` and the time components in `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. The entries of `nodenum` and `timecompo` give the columns.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetColumn_test_4.F90)
!
! See also: [[csrMat_setColumn3b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn13(obj, nodenum, ivar, &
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
    !! scalar written to every stored entry of the columns
  END SUBROUTINE csrMat_setColumn13
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                      setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns from a vector, given nodes and time components
!
! Sets several columns of a sparse matrix from the vector `VALUE`.
! In each of these columns, row `i` gets `VALUE(i)`.
! The columns belong to the nodes in `nodenum`, physical variable `ivar`,
! space component `spacecompo` and the time components in `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. The entries of `nodenum` and `timecompo` give the columns.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetColumn_test_4.F90)
!
! See also: [[csrMat_setColumn1b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn14(obj, nodenum, ivar, &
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
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn14
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                     setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets several columns to a scalar, given nodes and space components
!
! Sets every stored entry of several columns to `VALUE`.
! The columns belong to the nodes in `nodenum`, physical variable `ivar`,
! the space components in `spacecompo` and time component `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. The entries of `nodenum` and `spacecompo` give the columns.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetColumn_test_4.F90)
!
! See also: [[csrMat_setColumn3b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn15(obj, nodenum, ivar, &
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
    !! scalar written to every stored entry of the columns
  END SUBROUTINE csrMat_setColumn15
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!                                                      setColumn@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Sets columns from a vector, given nodes and space components
!
! Sets several columns of a sparse matrix from the vector `VALUE`.
! In each of these columns, row `i` gets `VALUE(i)`.
! The columns belong to the nodes in `nodenum`, physical variable `ivar`,
! the space components in `spacecompo` and time component `timecompo`.
! The routine reads the column numbers from the column DOF map of
! `obj`. The entries of `nodenum` and `spacecompo` give the columns.
!
! A row that does not store a column stays unchanged. The routine
! adds no new entry.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/SetColumn_test_4.F90)
!
! See also: [[csrMat_setColumn1b]]

INTERFACE SetColumn
  MODULE SUBROUTINE csrMat_setColumn16(obj, nodenum, ivar, &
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
    !! column values, `SIZE(VALUE)` is at least the number of rows
  END SUBROUTINE csrMat_setColumn16
END INTERFACE SetColumn

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_SetColMethods
