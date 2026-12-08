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

MODULE CSRMatrix_GetColMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE

PRIVATE
PUBLIC :: GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one column of a sparse matrix
!
! Gets the column `iColumn` of `obj` and stores it in `VALUE`.
! Entry `i` of `VALUE` is the matrix value at row `i` and column `iColumn`.
! Rows with no stored entry in that column get zero.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE`. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE` with the column. In that case `scale` is not used.
!
! @note
! Allocate `VALUE` before the call. Its size must be at least the number
! of rows of `obj`.
! @endnote
!
! A debug build checks the size of `VALUE` and that each column index
! is between 1 and the number of columns. On an error it writes a
! message and returns without changing `VALUE`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetColumn_test_1.F90)
! - [test 5](|base|CSRMatrix/examples/GetColumn_test_5.F90)
!
! See also: [[csrMat_GetColumn1b]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn1(obj, iColumn, VALUE, scale, &
    & addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iColumn
    !! column index
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn1
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several columns of a sparse matrix into one vector
!
! Gets the sum of the columns listed in `iColumn` and stores it in
! `VALUE`. Entry `i` of `VALUE` comes from row `i` of `obj`.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale` times the
! sum of the columns to `VALUE`. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE` with the sum of the columns. In that case `scale` is not used.
!
! @note
! Allocate `VALUE` before the call. Its size must be at least the number
! of rows of `obj`.
! @endnote
!
! A debug build checks the size of `VALUE` and that each column index
! is between 1 and the number of columns. On an error it writes a
! message and returns without changing `VALUE`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetColumn_test_1.F90)
!   with an array of column indices
! - [test 4](|base|CSRMatrix/examples/GetColumn_test_4.F90)
!   sum of several columns
! - [test 5](|base|CSRMatrix/examples/GetColumn_test_5.F90)
!   with `addContribution = .FALSE.`
!
! See also: [[csrMat_GetColumn1]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn1b(obj, iColumn, VALUE, scale, &
    & addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iColumn(:)
    !! column indices
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn1b
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one column of a sparse matrix by node and dof
!
! Gets one column of `obj` and stores it in `VALUE`.
! The column index comes from the node number `nodenum` and the degree of
! freedom `idof`. Then the routine gets that column as
! [[csrMat_GetColumn1]] does.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE`. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE` with the column. In that case `scale` is not used.
!
! @note
! `idof` counts over all physical variables. For the second or a later
! variable, `idof` does not start from 1.
! @endnote
!
! @note
! The column index depends on the storage format of the matrix. The
! routine finds it with [[DOF_Method:GetNodeLoc]].
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetColumn_test_2.F90)
!
! See also: [[csrMat_GetColumn1]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn2(obj, nodenum, idof, VALUE, scale,  &
    & addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number, counted over all physical variables
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn2
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one column of a sparse matrix by node, variable and dof
!
! Gets one column of `obj` and stores it in `VALUE`.
! The column index comes from `nodenum`, `ivar` and `idof`. Here `idof`
! counts the degrees of freedom of the variable `ivar` only.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE`. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE` with the column. In that case `scale` is not used.
!
! @note
! The column index depends on the storage format of the matrix. The
! routine finds it with [[DOF_Method:GetNodeLoc]].
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetColumn_test_2.F90)
!   with `ivar`
!
! See also: [[csrMat_GetColumn1]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn3(obj, nodenum, ivar, idof, VALUE,  &
    & scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom number of the variable `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn3
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one column of a sparse matrix by node and components
!
! Gets one column of `obj` and stores it in `VALUE`.
! The column index comes from `nodenum`, `ivar`, `spacecompo` and
! `timecompo`.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE`. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE` with the column. In that case `scale` is not used.
!
! @note
! The column index depends on the storage format of the matrix. The
! routine finds it with [[DOF_Method:GetNodeLoc]].
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetColumn_test_2.F90)
!
! See also: [[csrMat_GetColumn1]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn4(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn4
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets columns for several time components of a node
!
! Gets the columns of `obj` for one node, one space component and
! several time components. The routine stores them in `VALUE`.
! The column indices come from `nodenum`, `ivar`, `spacecompo` and
! `timecompo`. The routine then treats them as [[csrMat_GetColumn1b]]
! does.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE` for each column. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE`.
! In that case `scale` is not used.
!
! In both cases `VALUE` gets the sum of the columns.
!
! @note
! The column indices depend on the storage format of the matrix. The
! routine finds them with [[DOF_Method:GetNodeLoc]].
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetColumn_test_3.F90)
!
! See also: [[csrMat_GetColumn4]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn5(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn5
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets columns for several space components of a node
!
! Gets the columns of `obj` for one node, several space components and
! one time component. The routine stores them in `VALUE`.
! The column indices come from `nodenum`, `ivar`, `spacecompo` and
! `timecompo`. The routine then treats them as [[csrMat_GetColumn1b]]
! does.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE` for each column. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE`.
! In that case `scale` is not used.
!
! In both cases `VALUE` gets the sum of the columns.
!
! @note
! The column indices depend on the storage format of the matrix. The
! routine finds them with [[DOF_Method:GetNodeLoc]].
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetColumn_test_3.F90)
!
! See also: [[csrMat_GetColumn4]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn6(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn6
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets columns for several nodes and time components
!
! Gets the columns of `obj` for several nodes, one space component and
! several time components. The routine stores them in `VALUE`.
! The column indices come from `nodenum`, `ivar`, `spacecompo` and
! `timecompo`. The routine then treats them as [[csrMat_GetColumn1b]]
! does.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE` for each column. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE`.
! In that case `scale` is not used.
!
! In both cases `VALUE` gets the sum of the columns.
!
! @note
! The column indices depend on the storage format of the matrix. The
! routine finds them with [[DOF_Method:GetNodeLoc]].
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetColumn_test_3.F90)
!
! See also: [[csrMat_GetColumn4]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn7(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn7
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!                                                       GetColumn@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets columns for several nodes and space components
!
! Gets the columns of `obj` for several nodes, several space components
! and one time component. The routine stores them in `VALUE`.
! The column indices come from `nodenum`, `ivar`, `spacecompo` and
! `timecompo`. The routine then treats them as [[csrMat_GetColumn1b]]
! does.
!
! If `addContribution` is `.TRUE.`, the routine adds `scale * column` to
! `VALUE` for each column. The default of `scale` is 1.
!
! If `addContribution` is absent or `.FALSE.`, the routine overwrites
! `VALUE`.
! In that case `scale` is not used.
!
! In both cases `VALUE` gets the sum of the columns.
!
! @note
! The column indices depend on the storage format of the matrix. The
! routine finds them with [[DOF_Method:GetNodeLoc]].
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetColumn_test_3.F90)
!
! See also: [[csrMat_GetColumn4]]

INTERFACE GetColumn
  MODULE SUBROUTINE csrMat_GetColumn8(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable number
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! column values, one entry per row, size at least `obj%csr%nrow`
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, used only if `addContribution` is true; default 1
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if `.TRUE.`, add to `VALUE`; default `.FALSE.` (overwrite)
  END SUBROUTINE csrMat_GetColumn8
END INTERFACE GetColumn

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_GetColMethods
