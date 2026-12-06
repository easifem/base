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

MODULE CSRMatrix_GetRowMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_
IMPLICIT NONE

PRIVATE
PUBLIC :: GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets one row of a sparse matrix into a dense vector
!
! This routine copies the row `irow` of `obj` into the dense vector
! `VALUE`. It does not depend on the storage pattern of the matrix.
!
! If `addContribution` is absent, the routine does the following.
!
! 1. It sets all entries of `VALUE` to zero.
! 2. It copies the nonzero entries of the row into `VALUE`.
!
! In this case `scale` is not used.
!
! If `addContribution` is present, the routine adds `scale * row` to
! `VALUE` and keeps the other entries. The default of `scale` is 1.
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! Passing `.FALSE.` also adds the row.
! @endwarning
!
! @note
! `SIZE(VALUE)` must be at least the number of columns of `obj`.
! `irow` must be in the range 1 to the number of rows of `obj`.
! These conditions are checked only in a debug build.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetRow_test_1.F90)
!
! See also: [[CSRMatrix_GetRowMethods:obj_GetRow1b]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow1(obj, irow, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! row index in the matrix
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the row, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of the row, default 1; used only if `addContribution`
    !! is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled row is added to VALUE
  END SUBROUTINE obj_GetRow1
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets several rows of a sparse matrix into one dense vector
!
! This routine stores the sum of the rows `irow` of `obj` in the dense
! vector `VALUE`. It does not depend on the storage pattern of the
! matrix.
!
! If `addContribution` is absent, the routine does the following.
!
! 1. It sets all entries of `VALUE` to zero.
! 2. It adds each row to `VALUE`.
!
! In this case `scale` is not used.
!
! If `addContribution` is present, the routine adds `scale` times each
! row to `VALUE`. The default of `scale` is 1.
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! Passing `.FALSE.` also adds the rows.
! @endwarning
!
! @note
! `SIZE(VALUE)` must be at least the number of columns of `obj`.
! Every entry of `irow` must be a valid row index.
! This routine does not check these conditions.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetRow_test_2.F90)
! - [test 5](|base|CSRMatrix/examples/GetRow_test_5.F90)
!
! See also: [[CSRMatrix_GetRowMethods:obj_GetRow1]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow1b(obj, irow, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow(:)
    !! row indices in the matrix
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the rows, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of each row, default 1; used only if
    !! `addContribution` is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled rows are added to VALUE
  END SUBROUTINE obj_GetRow1b
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the row of a node and a degree of freedom
!
! This routine finds the row index from `nodenum` and `idof`. Then it
! gets that row into `VALUE`, as the version with `irow` does.
! The row index depends on the storage format of the matrix.
!
! If `addContribution` is absent, `VALUE` is set to the row. If it is
! present, `scale * row` is added to `VALUE`. The default of `scale`
! is 1.
!
! @note
! The degrees of freedom are numbered continuously over all physical
! variables. The `idof` of the second variable does not start from 1.
! @endnote
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! @endwarning
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetRow_test_3.F90)
!
! See also: [[DOF_Method:GetNodeLoc]], [[CSRMatrix_GetRowMethods:obj_GetRow1]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow2(obj, nodenum, idof, VALUE, scale, &
    & addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom, numbered over all physical variables
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the row, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of the row, default 1; used only if `addContribution`
    !! is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled row is added to VALUE
  END SUBROUTINE obj_GetRow2
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the row of a node, a variable and a degree of freedom
!
! This routine finds the row index from `nodenum`, `ivar` and `idof`.
! Then it gets that row into `VALUE`, as the version with `irow` does.
! The row index depends on the storage format of the matrix.
!
! If `addContribution` is absent, `VALUE` is set to the row. If it is
! present, `scale * row` is added to `VALUE`. The default of `scale`
! is 1.
!
! @note
! Here `idof` counts only the degrees of freedom of the variable `ivar`.
! @endnote
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! @endwarning
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetRow_test_3.F90)
!
! See also: [[DOF_Method:GetNodeLoc]], [[CSRMatrix_GetRowMethods:obj_GetRow1]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow3(obj, nodenum, ivar, idof, VALUE, scale, &
    & addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: idof
    !! degree of freedom of the variable `ivar`
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the row, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of the row, default 1; used only if `addContribution`
    !! is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled row is added to VALUE
  END SUBROUTINE obj_GetRow3
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the row of a node, a variable, a space and a time component
!
! This routine finds the row index from `nodenum`, `ivar`, `spacecompo`
! and `timecompo`. Then it gets that row into `VALUE`, as the version
! with `irow` does. The row index depends on the storage format of the
! matrix.
!
! If `addContribution` is absent, `VALUE` is set to the row. If it is
! present, `scale * row` is added to `VALUE`. The default of `scale`
! is 1.
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! @endwarning
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetRow_test_4.F90)
!
! See also: [[DOF_Method:GetNodeLoc]], [[CSRMatrix_GetRowMethods:obj_GetRow1]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow4(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the row, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of the row, default 1; used only if `addContribution`
    !! is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled row is added to VALUE
  END SUBROUTINE obj_GetRow4
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the rows of one node and several time components
!
! This routine finds one row for each entry of `timecompo`. Then it
! gets all these rows into `VALUE`, as the version with a vector
! `irow` does. The row index depends on the storage format of the
! matrix.
!
! If `addContribution` is absent, `VALUE` is set to the sum of the
! rows. If it is
! present, `scale` times each row is added to `VALUE`. The default of
! `scale` is 1.
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! @endwarning
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetRow_test_4.F90)
!
! See also: [[DOF_Method:GetNodeLoc]],
! [[CSRMatrix_GetRowMethods:obj_GetRow1b]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow5(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the rows, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of each row, default 1; used only if
    !! `addContribution` is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled rows are added to VALUE
  END SUBROUTINE obj_GetRow5
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the rows of one node and several space components
!
! This routine finds one row for each entry of `spacecompo`. Then it
! gets all these rows into `VALUE`, as the version with a vector
! `irow` does. The row index depends on the storage format of the
! matrix.
!
! If `addContribution` is absent, `VALUE` is set to the sum of the
! rows. If it is
! present, `scale` times each row is added to `VALUE`. The default of
! `scale` is 1.
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! @endwarning
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetRow_test_4.F90)
!
! See also: [[DOF_Method:GetNodeLoc]],
! [[CSRMatrix_GetRowMethods:obj_GetRow1b]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow6(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the rows, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of each row, default 1; used only if
    !! `addContribution` is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled rows are added to VALUE
  END SUBROUTINE obj_GetRow6
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the rows of several nodes and several time components
!
! This routine finds the rows of all nodes in `nodenum` and all time
! components in `timecompo`. Then it gets all these rows into `VALUE`,
! as the version with a vector `irow` does. The row index depends on
! the storage format of the matrix.
!
! If `addContribution` is absent, `VALUE` is set to the sum of the
! rows. If it is
! present, `scale` times each row is added to `VALUE`. The default of
! `scale` is 1.
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! @endwarning
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetRow_test_4.F90)
!
! See also: [[DOF_Method:GetNodeLoc]],
! [[CSRMatrix_GetRowMethods:obj_GetRow1b]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow7(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component
    INTEGER(I4B), INTENT(IN) :: timecompo(:)
    !! time components
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the rows, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of each row, default 1; used only if
    !! `addContribution` is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled rows are added to VALUE
  END SUBROUTINE obj_GetRow7
END INTERFACE GetRow

!----------------------------------------------------------------------------
!                                                          GetRow@getMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-07-24
! summary: Gets the rows of several nodes and several space components
!
! This routine finds the rows of all nodes in `nodenum` and all space
! components in `spacecompo`. Then it gets all these rows into `VALUE`,
! as the version with a vector `irow` does. The row index depends on
! the storage format of the matrix.
!
! If `addContribution` is absent, `VALUE` is set to the sum of the
! rows. If it is
! present, `scale` times each row is added to `VALUE`. The default of
! `scale` is 1.
!
! @warning
! Only the presence of `addContribution` is tested, not its value.
! @endwarning
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetRow_test_4.F90)
!
! See also: [[DOF_Method:GetNodeLoc]],
! [[CSRMatrix_GetRowMethods:obj_GetRow1b]]

INTERFACE GetRow
  MODULE SUBROUTINE obj_GetRow8(obj, nodenum, ivar, spacecompo, &
    & timecompo, VALUE, scale, addContribution)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable
    INTEGER(I4B), INTENT(IN) :: spacecompo(:)
    !! space components
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component
    REAL(DFP), INTENT(INOUT) :: VALUE(:)
    !! dense vector that receives the rows, SIZE(VALUE) >= number of
    !! columns of obj
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor of each row, default 1; used only if
    !! `addContribution` is present
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: addContribution
    !! if present, the scaled rows are added to VALUE
  END SUBROUTINE obj_GetRow8
END INTERFACE GetRow

END MODULE CSRMatrix_GetRowMethods
