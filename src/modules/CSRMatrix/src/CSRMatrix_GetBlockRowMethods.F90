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

MODULE CSRMatrix_GetBlockRowMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE
PRIVATE

PUBLIC :: GetBlockRow

!----------------------------------------------------------------------------
!                                                     getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one row of a block of a block matrix, given the row number
!
! The routine copies the entries of row `irow` that lie in block column
! `jvar` into `VALUE`. It sets all other entries of `VALUE` to zero.
!
! If `addContribution` is present, the routine adds `scale * entries` to
! `VALUE` instead. The default of `scale` is 1. The routine ignores
! `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage. Only debug builds check this.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetBlockRow_test_1.F90)
!   with a global row number
! - [test 4](|base|CSRMatrix/examples/GetBlockRow_test_4.F90)
!   with a sparse matrix
!
! See also: [[csrMat_getBlockRow1b]], [[csrMat_getBlockRow2]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow1(obj, jvar, irow, VALUE, scale, &
    & addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number, between 1 and the number of rows of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow1
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow1
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                     getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several rows of a block of a block matrix into one vector
!
! The routine copies the entries of the rows listed in `irow` that lie
! in block column `jvar` into `VALUE`. It sets all other entries of
! `VALUE` to zero.
!
! The routine reads the rows in order. A later row overwrites an earlier
! row at the same column.
!
! If `addContribution` is present, the routine adds `scale * entries` of
! every listed row to `VALUE` instead. The default of `scale` is 1. The
! routine ignores `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetBlockRow_test_1.F90)
!   with a list of rows
! - [test 4](|base|CSRMatrix/examples/GetBlockRow_test_4.F90)
!   with a sparse matrix
!
! See also: [[csrMat_getBlockRow1]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow1b(obj, jvar, irow, VALUE, scale, &
    & addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: irow(:)
    !! row numbers, each between 1 and the number of rows of `obj`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow1b
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow1b
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                     getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one row of a block of a block matrix, given a node and a
! dof
!
! The routine finds the row of node `nodenum` and degree of freedom
! `idof`. It copies the entries of that row that lie in block column
! `jvar` into `VALUE`. It sets all other entries of `VALUE` to zero.
!
! The dof count runs over all physical variables without restarting.
! The first `idof` of a second or later variable is not 1.
!
! If `addContribution` is present, the routine adds `scale * entries` to
! `VALUE` instead. The default of `scale` is 1. The routine ignores
! `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetBlockRow_test_2.F90)
!   with a node and a dof
!
! See also: [[csrMat_getBlockRow1]], [[csrMat_getBlockRow3]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow2(obj, jvar, nodenum, idof, VALUE, &
    & scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom, counted over all physical variables
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow2
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow2
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                    getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one row of a block of a block matrix, given a variable,
! a node and a dof
!
! The routine finds the row of node `nodenum` and degree of freedom
! `idof` of physical variable `ivar`. It copies the entries of that row
! that lie in block column `jvar` into `VALUE`. It sets all other
! entries of `VALUE` to zero.
!
! `idof` counts the dofs of `ivar` only. It runs from 1 to the number of
! dofs of `ivar`.
!
! If `addContribution` is present, the routine adds `scale * entries` to
! `VALUE` instead. The default of `scale` is 1. The routine ignores
! `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetBlockRow_test_2.F90)
!   with a row of variable `ivar`
!
! See also: [[csrMat_getBlockRow2]], [[csrMat_getBlockRow4]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow3(obj, ivar, jvar, nodenum, idof, &
    & VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of `ivar`, from 1 to its number of dofs
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow3
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow3
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                    getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one row of a block of a block matrix, given a variable,
! a node and its space and time components
!
! The routine finds the row of node `nodenum` with space component
! `spacecompo` and time component `timecompo` of variable `ivar`.
! It copies the entries of that row that lie in block column `jvar`
! into `VALUE`. It sets all other entries of `VALUE` to zero.
!
! If `addContribution` is present, the routine adds `scale * entries` to
! `VALUE` instead. The default of `scale` is 1. The routine ignores
! `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetBlockRow_test_2.F90)
!   with space and time components
!
! See also: [[csrMat_getBlockRow3]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow4(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow4
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow4
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                    getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several rows of a block of a block matrix, given one node,
! one space component and a list of time components
!
! The routine finds the row of node `nodenum` for each entry of
! `timecompo`, with space component `spacecompo` of variable `ivar`.
! It copies the entries of these rows that lie in block column `jvar`
! into `VALUE`. It sets all other entries of `VALUE` to zero.
!
! The routine reads the rows in the order of `timecompo`. A later row
! overwrites an earlier row at the same column.
!
! If `addContribution` is present, the routine adds `scale * entries` of
! every row to `VALUE` instead. The default of `scale` is 1. The
! routine ignores `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetBlockRow_test_3.F90)
!   with a list of time components
!
! See also: [[csrMat_getBlockRow4]], [[csrMat_getBlockRow1b]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow5(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow5
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow5
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                    getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several rows of a block of a block matrix, given one node,
! a list of space components and one time component
!
! The routine finds the row of node `nodenum` for each entry of
! `spacecompo`, with time component `timecompo` of variable `ivar`.
! It copies the entries of these rows that lie in block column `jvar`
! into `VALUE`. It sets all other entries of `VALUE` to zero.
!
! The routine reads the rows in the order of `spacecompo`. A later row
! overwrites an earlier row at the same column.
!
! If `addContribution` is present, the routine adds `scale * entries` of
! every row to `VALUE` instead. The default of `scale` is 1. The
! routine ignores `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetBlockRow_test_3.F90)
!   with a list of space components
!
! See also: [[csrMat_getBlockRow4]], [[csrMat_getBlockRow1b]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow6(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of `ivar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow6
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow6
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                    getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several rows of a block of a block matrix, given a list of
! nodes, one space component and a list of time components
!
! The routine finds the row of each node in `nodenum` for each entry of
! `timecompo`, with space component `spacecompo` of variable `ivar`.
! It copies the entries of these rows that lie in block column `jvar`
! into `VALUE`. It sets all other entries of `VALUE` to zero.
!
! A later row overwrites an earlier row at the same column.
!
! If `addContribution` is present, the routine adds `scale * entries` of
! every row to `VALUE` instead. The default of `scale` is 1. The
! routine ignores `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetBlockRow_test_3.F90)
!   with lists of nodes and time components
!
! See also: [[csrMat_getBlockRow5]], [[csrMat_getBlockRow1b]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow7(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow7
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow7
END INTERFACE getBlockRow

!----------------------------------------------------------------------------
!                                                    getBlockRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several rows of a block of a block matrix, given a list of
! nodes, a list of space components and one time component
!
! The routine finds the row of each node in `nodenum` for each entry of
! `spacecompo`, with time component `timecompo` of variable `ivar`.
! It copies the entries of these rows that lie in block column `jvar`
! into `VALUE`. It sets all other entries of `VALUE` to zero.
!
! A later row overwrites an earlier row at the same column.
!
! If `addContribution` is present, the routine adds `scale * entries` of
! every row to `VALUE` instead. The default of `scale` is 1. The
! routine ignores `scale` when `addContribution` is absent.
!
! @note
! Only the presence of `addContribution` matters. Its value is not used.
! @endnote
!
! @note
! The matrix must use `FMT_DOF` storage.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetBlockRow_test_3.F90)
!   with lists of nodes and space components
!
! See also: [[csrMat_getBlockRow6]], [[csrMat_getBlockRow1b]]

INTERFACE
  MODULE SUBROUTINE csrMat_getBlockRow8(obj, ivar, jvar, nodenum, &
    & spacecompo, timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! the block matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! block column number to read
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components of `ivar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! the row, indexed by column number; `SIZE(VALUE)` must be
    !! at least the number of columns of `obj`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1; used only with `addContribution`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, adds to `VALUE` instead of overwriting it
  END SUBROUTINE csrMat_getBlockRow8
END INTERFACE

INTERFACE getBlockRow
  MODULE PROCEDURE csrMat_getBlockRow8
END INTERFACE getBlockRow

END MODULE CSRMatrix_GetBlockRowMethods
