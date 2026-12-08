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

MODULE CSRMatrix_GetBlockColMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: GetBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one matrix column, in the rows of one physical variable.
!
! Gets the entries of column `iColumn` that lie in the rows of the
! physical variable `ivar`. The result goes into `VALUE`.
!
! The routine works on block matrices in `FMT_DOF` storage format.
!
! If `addContribution` is absent or `.FALSE.`, the routine does the
! following for each row of `ivar`.
!
! 1. It sets the entry of `VALUE` to zero.
! 2. It copies the stored matrix entry of the column.
!    An entry that is not stored stays zero.
!
! In this case the routine ignores `scale`.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale` times the
! matrix entry to `VALUE`. The default of `scale` is 1. An entry that
! is not stored adds nothing.
!
! Entries of `VALUE` outside the rows of `ivar` do not change.
!
! @note
! `VALUE` uses the row numbers of the whole matrix. Its size must reach
! the last row of `ivar`.
! @endnote
!
! A debug build checks `iColumn`, `ivar`, the storage format of the row
! DOF and the size of `VALUE`. On an error it writes a message and
! returns without changing `VALUE`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetBlockColumn_test_1.F90)
! - [test 8](|base|CSRMatrix/examples/GetBlockColumn_test_8.F90)
! - [test 10](|base|CSRMatrix/examples/GetBlockColumn_test_10.F90)
!
! See also: [[csrMat_getBlockColumn1b]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn1(obj, ivar, iColumn, &
    & VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: iColumn
    !! global column number
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the entry to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn1
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn1
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several matrix columns, in the rows of one physical
!   variable.
!
! Gets the entries of the columns in `iColumn` that lie in the rows of
! the physical variable `ivar`. The result goes into `VALUE`.
!
! The routine works on block matrices in `FMT_DOF` storage format.
!
! If `addContribution` is `.TRUE.`, the routine adds the entries of all
! columns, each multiplied by `scale`, to `VALUE`. The default of
! `scale` is 1.
! The old content of `VALUE` is kept.
!
! If `addContribution` is absent or `.FALSE.`, the routine ignores
! `scale`. For each row
! of `ivar`, it sets the entry of `VALUE` to the sum of the entries of
! all columns. So both modes give the sum of the columns.
!
! Entries of `VALUE` outside the rows of `ivar` do not change.
!
! @note
! `VALUE` uses the row numbers of the whole matrix. Its size must reach
! the last row of `ivar`.
! @endnote
!
! A debug build checks each entry of `iColumn`, `ivar`, the storage
! format of the row DOF and the size of `VALUE`. On an error it writes
! a message and returns without changing `VALUE`.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetBlockColumn_test_2.F90)
! - [test 9](|base|CSRMatrix/examples/GetBlockColumn_test_9.F90)
! - [test 10](|base|CSRMatrix/examples/GetBlockColumn_test_10.F90)
!
! See also: [[csrMat_getBlockColumn1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn1b(obj, ivar, iColumn, &
    & VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: iColumn(:)
    !! global column numbers
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the sum to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn1b
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn1b
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the column of a node and a global DOF, in the rows of
!   one physical variable.
!
! Gets one matrix column, in the rows of the physical variable `ivar`.
! The routine finds the column from `nodenum` and `idof`, using the
! DOF object of the columns. The result goes into `VALUE`.
!
! The DOF numbers `idof` count across all physical variables. The first
! DOF of a later variable therefore does not have the number 1.
!
! Rows, `VALUE`, `scale` and `addContribution` work as in
! [[csrMat_getBlockColumn1]].
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetBlockColumn_test_3.F90)
!
! See also: [[csrMat_getBlockColumn1]], [[csrMat_getBlockColumn3]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn2(obj, ivar, nodenum, idof, &
    & VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! global DOF number of the column
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the entry to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn2
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn2
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the column of a node and a DOF of the variable `jvar`,
!   in the rows of one physical variable.
!
! Gets one matrix column, in the rows of the physical variable `ivar`.
! The routine finds the column from `jvar`, `nodenum` and `idof`, using
! the DOF object of the columns. The result goes into `VALUE`.
!
! The number `idof` counts the DOFs of the variable `jvar` only. It
! starts from 1 for each variable.
!
! Rows, `VALUE`, `scale` and `addContribution` work as in
! [[csrMat_getBlockColumn1]].
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetBlockColumn_test_4.F90)
!
! See also: [[csrMat_getBlockColumn1]], [[csrMat_getBlockColumn2]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn3(obj, ivar, jvar, nodenum, idof, &
    & VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the column
    INTEGER(I4B), INTENT(IN) :: idof
    !! DOF number of the column, counted within `jvar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the entry to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn3
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn3
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the column of a node, a space component and a time
!   component, in the rows of one physical variable.
!
! Gets one matrix column, in the rows of the physical variable `ivar`.
! The routine finds the column from `jvar`, `nodenum`, `spacecompo` and
! `timecompo`, using the DOF object of the columns.
! The result goes into `VALUE`.
!
! Rows, `VALUE`, `scale` and `addContribution` work as in
! [[csrMat_getBlockColumn1]].
!
! Examples
!
! - [test 5](|base|CSRMatrix/examples/GetBlockColumn_test_5.F90)
!
! See also: [[csrMat_getBlockColumn1]], [[csrMat_getBlockColumn5]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn4(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the column
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `jvar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `jvar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the entry to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn4
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn4
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the columns of a node, a space component and several
!   time components, in the rows of one physical variable.
!
! Gets the columns for the time components in `timecompo`, in the rows
! of the physical variable `ivar`. The routine finds the columns from
! `jvar`, `nodenum`, `spacecompo` and `timecompo`, using the DOF object
! of the columns. The result goes into `VALUE`.
!
! With several columns, `VALUE` gets the sum of the columns. If
! `addContribution` is `.TRUE.`, the routine adds `scale` times this sum
! to `VALUE`.
!
! Rows, `VALUE`, `scale` and `addContribution` work as in
! [[csrMat_getBlockColumn1b]].
!
! Examples
!
! - [test 6](|base|CSRMatrix/examples/GetBlockColumn_test_6.F90)
!
! See also: [[csrMat_getBlockColumn4]], [[csrMat_getBlockColumn6]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn5(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `jvar`
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of `jvar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the sum to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn5
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn5
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the columns of a node, several space components and a
!   time component, in the rows of one physical variable.
!
! Gets the columns for the space components in `spacecompo`, in the
! rows of the physical variable `ivar`. The routine finds the columns
! from `jvar`, `nodenum`, `spacecompo` and `timecompo`, using the DOF
! object of the columns. The result goes into `VALUE`.
!
! With several columns, `VALUE` gets the sum of the columns. If
! `addContribution` is `.TRUE.`, the routine adds `scale` times this sum
! to `VALUE`.
!
! Rows, `VALUE`, `scale` and `addContribution` work as in
! [[csrMat_getBlockColumn1b]].
!
! Examples
!
! - [test 6](|base|CSRMatrix/examples/GetBlockColumn_test_6.F90)
!
! See also: [[csrMat_getBlockColumn4]], [[csrMat_getBlockColumn5]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn6(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of `jvar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `jvar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the sum to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn6
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn6
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the columns of several nodes, a space component and
!   several time components, in the rows of one physical variable.
!
! Gets the columns for the nodes in `nodenum` and the time components
! in `timecompo`, in the rows of the physical variable `ivar`. The
! routine finds the columns from `jvar`, `nodenum`, `spacecompo` and
! `timecompo`, using the DOF object of the columns.
! The result goes into `VALUE`.
!
! With several columns, `VALUE` gets the sum of the columns. If
! `addContribution` is `.TRUE.`, the routine adds `scale` times this sum
! to `VALUE`.
!
! Rows, `VALUE`, `scale` and `addContribution` work as in
! [[csrMat_getBlockColumn1b]].
!
! Examples
!
! - [test 7](|base|CSRMatrix/examples/GetBlockColumn_test_7.F90)
!
! See also: [[csrMat_getBlockColumn5]], [[csrMat_getBlockColumn8]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn7(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `jvar`
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of `jvar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the sum to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn7
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn7
END INTERFACE getBlockColumn

!----------------------------------------------------------------------------
!                                                  getBlockColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the columns of several nodes, several space components
!   and a time component, in the rows of one physical variable.
!
! Gets the columns for the nodes in `nodenum` and the space components
! in `spacecompo`, in the rows of the physical variable `ivar`. The
! routine finds the columns from `jvar`, `nodenum`, `spacecompo` and
! `timecompo`, using the DOF object of the columns.
! The result goes into `VALUE`.
!
! With several columns, `VALUE` gets the sum of the columns. If
! `addContribution` is `.TRUE.`, the routine adds `scale` times this sum
! to `VALUE`.
!
! Rows, `VALUE`, `scale` and `addContribution` work as in
! [[csrMat_getBlockColumn1b]].
!
! Examples
!
! - [test 7](|base|CSRMatrix/examples/GetBlockColumn_test_7.F90)
!
! See also: [[csrMat_getBlockColumn6]], [[csrMat_getBlockColumn7]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockColumn8(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block matrix in `FMT_DOF` storage format
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable that selects the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers of the columns
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of `jvar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `jvar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column entries, set in the rows of `ivar`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only with `addContribution`; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add `scale` times the sum to `VALUE`; default `.FALSE.`
  END SUBROUTINE csrMat_getBlockColumn8
END INTERFACE

INTERFACE getBlockColumn
  MODULE PROCEDURE csrMat_getBlockColumn8
END INTERFACE getBlockColumn

END MODULE CSRMatrix_GetBlockColMethods
