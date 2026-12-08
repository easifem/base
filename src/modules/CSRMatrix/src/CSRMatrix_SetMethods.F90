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

MODULE CSRMatrix_SetMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE

PRIVATE
PUBLIC :: Set
PUBLIC :: SetSingleValue
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: SetIA, SetJA
PUBLIC :: SetToSTMatrix

!----------------------------------------------------------------------------
!                                                            Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-14
! summary: Sets one stored value of the matrix by its position in `obj%A`
!
! Sets `obj%A(indx)` to `VALUE`.
! The position `indx` counts the stored entries, not the matrix columns.
!
! @note
! The routine does not check `indx`.
! It must lie between 1 and `SIZE(obj%A)`.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetSingleValue_test_1.F90)

INTERFACE SetSingleValue
  MODULE PURE SUBROUTINE obj_SetSingleValue(obj, indx, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: indx
    !! position in `obj%A`, from 1 to `SIZE(obj%A)`
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value
  END SUBROUTINE obj_SetSingleValue
END INTERFACE SetSingleValue

!----------------------------------------------------------------------------
!                                                            Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets the block of the matrix at the given nodes from a matrix
!
! Sets the entries of the rows and columns of the nodes in `nodenum`.
! The rows and columns cover all degrees of freedom (dofs) at these nodes.
! Usually `VALUE` is an element matrix.
! In index form, this is `obj(nodenum, nodenum) = VALUE`.
!
! The rows and columns of `VALUE` follow the storage format of the dofs
! of `obj`.
! Use [[CSRMatrix_SetMethods:obj_Set1]] when the format of `VALUE`
! can differ.
!
! @note
! The routine changes only entries that are in the sparsity pattern.
! It skips the others without an error.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Set_test_1.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set1]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set0(obj, nodenum, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values, shape `[SIZE(nodenum)*tdof, SIZE(nodenum)*tdof]`,
    !! where `tdof` is the total number of dofs per node
  END SUBROUTINE obj_Set0
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                            Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets the block of the matrix at the given nodes from a matrix
!   with a given storage format
!
! Sets the entries of the rows and columns of the nodes in `nodenum`.
! The rows and columns cover all degrees of freedom (dofs) at these nodes.
! Usually `VALUE` is an element matrix.
! In index form, this is `obj(nodenum, nodenum) = VALUE`.
!
! `storageFMT` tells the dof order in `VALUE`.
! The routine converts `VALUE` to the storage format of `obj` when the
! two differ.
! An element matrix usually uses `FMT_DOF`.
!
! @note
! `storageFMT` must be `FMT_NODES` or `FMT_DOF`. For any other value
! the routine sets nothing and returns. In debug mode it also prints an
! error message.
! @endnote
!
! The routine is not `PURE`, because it can print the error message.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/Set_test_2.F90)
! - [test 6](|base|CSRMatrix/examples/Set_test_6.F90)
!   passes an invalid `storageFMT`
!
! See also: [[CSRMatrix_SetMethods:obj_Set0]]

INTERFACE Set
  MODULE SUBROUTINE obj_Set1(obj, nodenum, VALUE, storageFMT)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values, shape `[SIZE(nodenum)*tdof, SIZE(nodenum)*tdof]`,
    !! where `tdof` is the total number of dofs per node
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`, `FMT_NODES` or `FMT_DOF`
  END SUBROUTINE obj_Set1
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets every stored value of the matrix to a scalar
!
! Sets all stored entries of `obj` to `VALUE`.
! The sparsity pattern does not change.
! This routine also defines the assignment `obj = VALUE`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Set_test_1.F90)

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set2(obj, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of every stored entry
  END SUBROUTINE obj_Set2
END INTERFACE Set

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE obj_Set2
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets the entry in row `irow` and column `icolumn`
!
! Sets the entry `(irow, icolumn)` of the matrix to `VALUE`.
! `irow` and `icolumn` are row and column numbers of the matrix.
! If the entry is not in the sparsity pattern, nothing changes.
!
! With more than one degree of freedom (dof) per node, you must know
! the dof numbering of the matrix.
! With one dof per node, the row and column numbers equal the node numbers.
!
! @warning
! Most users should call [[CSRMatrix_SetMethods:obj_Set4]] instead.
! It finds the row and column from node numbers and dofs.
! @endwarning
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Set_test_1.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set4]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set3(obj, irow, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: irow
    !! row index
    INTEGER(I4B), INTENT(IN) :: icolumn
    !! column index
    REAL(DFP), INTENT(IN) :: VALUE
    !! value
  END SUBROUTINE obj_Set3
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:         22 March 2021
! summary: Sets the entry given by two nodes and two dofs
!
! Sets one entry of the matrix to `VALUE`.
! The row is dof `iDOF` at node `iNodeNum`.
! The column is dof `jDOF` at node `jNodeNum`.
! If the entry is not in the sparsity pattern, nothing changes.
!
! @note
! `iDOF` and `jDOF` count over all dofs of the matrix.
! With two or more physical variables, the dofs of the later variables
! do not start from 1.
! Use [[CSRMatrix_SetMethods:obj_Set7]] to number them per variable.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Set_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Set_test_2.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set3]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set4(obj, iNodeNum, jNodeNum, iDOF, &
    & jDOF, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! row node number
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! column node number
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! col degree of freedom
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the entry
  END SUBROUTINE obj_Set4
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                            Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:         22 March 2021
! summary: Sets the block of the matrix at the given nodes to a scalar
!
! Sets every entry in the rows and columns of the nodes in `nodenum`
! to `VALUE`.
! The rows and columns cover all degrees of freedom at these nodes.
! In index form, this is `obj(nodenum, nodenum) = VALUE`.
! The routine skips entries outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Set_test_1.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set0]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set5(obj, nodenum, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the selected entries
  END SUBROUTINE obj_Set5
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                            Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:         22 March 2021
! summary: Sets a block of the matrix for two physical variables from a
!   matrix
!
! Sets the entries whose rows belong to variable `ivar` at the nodes
! `iNodeNum`, and whose columns belong to variable `jvar` at the nodes
! `jNodeNum`.
! The rows and columns cover all dofs of these variables at these nodes.
! Usually `VALUE` is an element matrix.
!
! The rows and columns of `VALUE` follow the storage format of the dofs
! of `obj`.
! The routine changes only entries in the sparsity pattern.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/Set_test_3.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set0]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set6(obj, iNodeNum, jNodeNum, &
    & ivar, jvar, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values, one row per row dof and one column per column dof
  END SUBROUTINE obj_Set6
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:         22 March 2021
! summary: Sets the entry given by two nodes, two variables and two dofs
!
! Sets one entry of the matrix to `VALUE`.
! The row is dof `iDOF` of variable `ivar` at node `iNodeNum`.
! The column is dof `jDOF` of variable `jvar` at node `jNodeNum`.
! If the entry is not in the sparsity pattern, nothing changes.
!
! `iDOF` and `jDOF` count within their own variable, starting from 1.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/Set_test_3.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set4]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set7(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, iDOF, jDOF, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! row node number
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! column node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom, within variable `ivar`
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! column degree of freedom, within variable `jvar`
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the entry
  END SUBROUTINE obj_Set7
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:         22 March 2021
! summary: Sets a block of the matrix for one dof of each of two variables
!
! Sets the entries whose rows are dof `iDOF` of variable `ivar` at the
! nodes `iNodeNum`.
! The columns are dof `jDOF` of variable `jvar` at the nodes `jNodeNum`.
! Entry `(ii, kk)` of the block gets `VALUE(ii, kk)`.
! The routine skips entries outside the sparsity pattern.
!
! `iDOF` and `jDOF` count within their own variable, starting from 1.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/Set_test_3.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set7]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set8(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, iDOF, jDOF, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom, within variable `ivar`
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! column degree of freedom, within variable `jvar`
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! values, shape `[SIZE(iNodeNum), SIZE(jNodeNum)]`
  END SUBROUTINE obj_Set8
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets one entry given by two nodes, two variables and the space
!   and time components
!
! Sets one entry of the matrix to `VALUE`.
! The row is the dof of variable `ivar` at node `iNodeNum` with space
! component `ispacecompo` and time component `itimecompo`.
! The column is the dof of variable `jvar` at node `jNodeNum` with space
! component `jspacecompo` and time component `jtimecompo`.
! If the entry is not in the sparsity pattern, nothing changes.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Set_test_4.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set3]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set9(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! row node number
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! column node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the row
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the row
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the column
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the column
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the entry
  END SUBROUTINE obj_Set9
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                            Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets a block of the matrix for two variables to a scalar
!
! Sets every entry of a block of the matrix to `VALUE`.
! The rows cover all dofs of variable `ivar` at the nodes `iNodeNum`.
! The columns cover all dofs of variable `jvar` at the nodes `jNodeNum`.
! The routine skips entries outside the sparsity pattern.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/Set_test_3.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set6]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set10(obj, iNodeNum, jNodeNum, &
    & ivar, jvar, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the selected entries
  END SUBROUTINE obj_Set10
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets a block of the matrix to a scalar for one dof of each of
!   two variables
!
! Sets every entry of a block of the matrix to `VALUE`.
! The rows are dof `iDOF` of variable `ivar` at the nodes `iNodeNum`.
! The columns are dof `jDOF` of variable `jvar` at the nodes `jNodeNum`.
! The routine skips entries outside the sparsity pattern.
!
! `iDOF` and `jDOF` count within their own variable, starting from 1.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/Set_test_3.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set8]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set11(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, iDOF, jDOF, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom, within variable `ivar`
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! column degree of freedom, within variable `jvar`
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the selected entries
  END SUBROUTINE obj_Set11
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets a block to a scalar by nodes, space and time components
!
! Sets every entry of a block of the matrix to `VALUE`.
! The rows are the dofs of variable `ivar` at the nodes `iNodeNum`.
! They have the space component `ispacecompo` and the time component
! `itimecompo`.
! The columns are the dofs of variable `jvar` at the nodes `jNodeNum`.
! They have the space component `jspacecompo` and the time component
! `jtimecompo`.
! The routine skips entries outside the sparsity pattern.
!
! This version takes several nodes but one space and one time component.
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/Set_test_4.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set9]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set12(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the rows
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the selected entries
  END SUBROUTINE obj_Set12
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Sets a block to a scalar by nodes, space and time components
!
! Sets every entry of a block of the matrix to `VALUE`.
! The rows are the dofs of variable `ivar` at the nodes `iNodeNum`.
! They have the space component `ispacecompo` and the time components
! `itimecompo`.
! The columns are the dofs of variable `jvar` at the nodes `jNodeNum`.
! They have the space component `jspacecompo` and the time components
! `jtimecompo`.
! The routine skips entries outside the sparsity pattern.
!
! This version takes one space component and several time components.
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/Set_test_4.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set9]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set13(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: ispacecompo
    !! space component of the rows
    INTEGER(I4B), INTENT(IN) :: itimecompo(:)
    !! time components of the rows
    INTEGER(I4B), INTENT(IN) :: jspacecompo
    !! space component of the columns
    INTEGER(I4B), INTENT(IN) :: jtimecompo(:)
    !! time components of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the selected entries
  END SUBROUTINE obj_Set13
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-25
! summary: Sets a block to a scalar by nodes, space and time components
!
! Sets every entry of a block of the matrix to `VALUE`.
! The rows are the dofs of variable `ivar` at the nodes `iNodeNum`.
! They have the space components `ispacecompo` and the time component
! `itimecompo`.
! The columns are the dofs of variable `jvar` at the nodes `jNodeNum`.
! They have the space components `jspacecompo` and the time component
! `jtimecompo`.
! The routine skips entries outside the sparsity pattern.
!
! This version takes several space components and one time component.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/Set_test_4.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_Set9]]

INTERFACE Set
  MODULE PURE SUBROUTINE obj_Set14(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: ispacecompo(:)
    !! space components of the rows
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the rows
    INTEGER(I4B), INTENT(IN) :: jspacecompo(:)
    !! space components of the columns
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! new value of the selected entries
  END SUBROUTINE obj_Set14
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: Copies the values of another matrix, with an optional scale
!
! Sets the stored values of `obj` to `scale * VALUE`.
! If `scale` is absent, it copies the values of `VALUE` unchanged.
!
! @note
! `obj` and `VALUE` must have the same sparsity pattern.
! The routine copies only the values, not the pattern.
! @endnote
!
! @note
! `obj` must be initiated before the call. In debug mode the routine
! checks that `obj%A` and `VALUE%A` are allocated and have the same
! size. If not, it prints an error and returns without changing `obj`.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Set_test_1.F90)
! - [test 5](|base|CSRMatrix/examples/Set_test_5.F90)
!   rejects a matrix with a different number of entries

INTERFACE Set
  MODULE SUBROUTINE obj_Set15(obj, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    TYPE(CSRMatrix_), INTENT(IN) :: VALUE
    !! matrix to copy from
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
  END SUBROUTINE obj_Set15
END INTERFACE Set

!----------------------------------------------------------------------------
!                                                        SetIA@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary: Sets one entry of the row pointer array `IA`
!
! Sets entry `irow` of the array `IA` of the sparsity pattern to `VALUE`.
! `IA(irow)` is the position in `JA` where row `irow` starts.
! Use this routine only while you build the sparsity pattern by hand.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetIA_test_1.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_SetJA]]

INTERFACE SetIA
  MODULE PURE SUBROUTINE obj_SetIA(obj, irow, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! position in `IA`
    INTEGER(I4B), INTENT(IN) :: VALUE
    !! new value of `IA(irow)`
  END SUBROUTINE obj_SetIA
END INTERFACE SetIA

!----------------------------------------------------------------------------
!                                                        SetJA@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary: Sets one entry of the column index array `JA`
!
! Sets entry `indx` of the array `JA` of the sparsity pattern to `VALUE`.
! `JA` holds the column number of each stored entry.
! Use this routine only while you build the sparsity pattern by hand.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetJA_test_1.F90)
!
! See also: [[CSRMatrix_SetMethods:obj_SetIA]]

INTERFACE SetJA
  MODULE PURE SUBROUTINE obj_SetJA(obj, indx, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: indx
    !! position in `JA`
    INTEGER(I4B), INTENT(IN) :: VALUE
    !! new column number
  END SUBROUTINE obj_SetJA
END INTERFACE SetJA

!----------------------------------------------------------------------------
!                                                             Set@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: Sets one time block of a space-time matrix from a space matrix
!
! Copies `scale * VALUE` into one block of the space-time matrix `obj`.
! The block lies in time row `itimecompo` and time column `jtimecompo`.
! This is useful in time discontinuous finite element methods.
! There the tangent matrix has one block for each pair of time components.
! You assemble a space matrix, such as a mass or stiffness matrix.
! Then you place it in the blocks that need it.
!
! @note
! `obj` must use the storage format `FMT_DOF`.
! Entry `(i, j)` of `VALUE` goes to row
! `(itimecompo - 1) * SIZE(VALUE, 1) + i` and column
! `(jtimecompo - 1) * SIZE(VALUE, 2) + j` of `obj`.
! @endnote
!
! The routine is fastest when each block of `obj` has the sparsity
! pattern of `VALUE`, in the same order. Then it finds each entry from
! the row lengths. Otherwise it searches the column in the row of `obj`.
! So `obj` can have extra entries, for example from coupling to other
! variables.
!
! An entry of `VALUE` that is not in the pattern of `obj` is skipped.
! Rows beyond the last row of `obj` are skipped too.
!
! If `scale` is absent, the routine uses 1.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetToSTMatrix_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/SetToSTMatrix_test_2.F90)
!   `obj` has an extra entry in its first row

INTERFACE SetToSTMatrix
  MODULE PURE SUBROUTINE obj_SetToSTMatrix1( &
    obj, VALUE, itimecompo, jtimecompo, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! space-time matrix, storage format `FMT_DOF`
    TYPE(CSRMatrix_), INTENT(IN) :: VALUE
    !! space matrix
    INTEGER(I4B), INTENT(IN) :: itimecompo
    !! time component of the block rows
    INTEGER(I4B), INTENT(IN) :: jtimecompo
    !! time component of the block columns
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! scale factor, default 1
  END SUBROUTINE obj_SetToSTMatrix1
END INTERFACE SetToSTMatrix

END MODULE CSRMatrix_SetMethods
