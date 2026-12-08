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

MODULE CSRMatrix_AddMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Add, Add_
PUBLIC :: AddToSTMatrix

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled matrix to the given rows and columns.
!
! Adds `scale * VALUE(i, j)` to the entry at row `row(i)` and column
! `col(j)`.
!
! The routine skips positions outside the sparsity pattern.

INTERFACE AddMaster
  MODULE PURE SUBROUTINE AddMaster1(obj, row, col, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: row(:), col(:)
    !! Node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! Element finite element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE AddMaster1
END INTERFACE AddMaster

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled scalar to all entries of the given rows and columns.
!
! Adds `scale * VALUE` to each entry whose row is in `row` and whose
! column is in `col`.
!
! The routine skips positions outside the sparsity pattern.

INTERFACE AddMaster
  MODULE PURE SUBROUTINE AddMaster2(obj, row, col, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: row(:), col(:)
    !! Node numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! Element finite element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE AddMaster2
END INTERFACE AddMaster

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled element matrix to the matrix.
!
! Adds `scale * VALUE` to the rows and columns of the nodes in
! `nodenum`. `VALUE` must use the storage format of `obj`.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_0]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add0(obj, nodenum, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! Node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! Element finite element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add0
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled element matrix to the matrix, with work arrays.
!
! Adds `scale * VALUE` to the rows and columns of the nodes in
! `nodenum`. `VALUE` must use the storage format of `obj`.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` hold the row indices. The first `ncol`
! entries of `col` hold the column indices.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_1.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add0]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_0(obj, nodenum, VALUE, scale, row, col, &
                                   nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! Node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! Element finite element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! needed for internal working
    !! size of `row` should be `.tdof. obj%csr%idof * size(nodenum)`
    !! size of `col` should be `.tdof. obj%csr%jdof * size(nodenum)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! data written in row and col
  END SUBROUTINE obj_Add_0
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled element matrix to the matrix.
!
! Adds `scale * VALUE` to the rows and columns of the nodes in
! `nodenum`. `VALUE` can be in `FMT_NODES` or `FMT_DOF` format.
!
! If `storageFMT` differs from the storage format of `obj`, the routine
! converts `VALUE` first.
! The rows follow `idof`: its storage format and its number of dofs per
! node.
! The columns follow `jdof` in the same way.
! So `VALUE` has `(.tdof. idof) * SIZE(nodenum)` rows and
! `(.tdof. jdof) * SIZE(nodenum)` columns.
!
! The routine skips positions outside the sparsity pattern.
!
! @note
! `storageFMT` must be `FMT_NODES` or `FMT_DOF`.
! For any other value, a Debug build stops with an error.
! A Release build leaves `obj` unchanged.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_2.F90)
! - [test 2](|base|CSRMatrix/examples/Add_test_7.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_1]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add1(obj, nodenum, VALUE, scale, storageFMT)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! Node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! Element finite element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! Storage format of element finite matrix
  END SUBROUTINE obj_Add1
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled element matrix to the matrix, with work arrays.
!
! Adds `scale * VALUE` to the rows and columns of the nodes in
! `nodenum`. `VALUE` can be in `FMT_NODES` or `FMT_DOF` format.
!
! If `storageFMT` equals the storage format of `idof` and `jdof`, the
! routine reads `VALUE` directly and leaves `m2` alone. Then `m2_nrow`
! and `m2_ncol` are 0.
!
! Otherwise the routine converts `VALUE` into `m2`. Then `m2_nrow` and
! `m2_ncol` give the size of the converted block.
! The rows follow `idof`: its storage format and its number of dofs per
! node.
! The columns follow `jdof` in the same way.
!
! The caller supplies the work arrays `m2`, `row` and `col`.
!
! @note
! `storageFMT` must be `FMT_NODES` or `FMT_DOF`.
! For any other value, a Debug build stops with an error.
! A Release build leaves `obj` unchanged and sets `m2_nrow`,
! `m2_ncol`, `nrow` and `ncol` to 0.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Add__test_3.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add1]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_1( &
    obj, nodenum, VALUE, scale, storageFMT, m2, m2_nrow, m2_ncol, row, &
    col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! Node numbers
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! Element finite element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! Storage format of element finite matrix
    REAL(DFP), INTENT(INOUT) :: m2(:, :)
    !! need for internal working
    !! Size should at least enough to hold value
    INTEGER(I4B), INTENT(OUT) :: m2_nrow, m2_ncol
    !! size of m2
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! needed for internal working
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
  END SUBROUTINE obj_Add_1
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled scalar to all stored values of the matrix.
!
! Computes `obj = obj + scale * VALUE` for every stored entry.
! Entries outside the sparsity pattern are not created.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_1.F90)

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add2(obj, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    REAL(DFP), INTENT(IN) :: VALUE
    REAL(DFP), INTENT(IN) :: scale
  END SUBROUTINE obj_Add2
END INTERFACE Add

INTERFACE Add_
  MODULE PROCEDURE obj_Add2
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled value to one entry given by row and column.
!
! Adds `scale * VALUE` to the entry at row `irow` and column `icolumn`.
! Both indices count degrees of freedom, not nodes.
!
! If the entry is outside the sparsity pattern, the routine adds nothing.
!
! @note
! Use this routine only if you know how `obj` orders its degrees of
! freedom. With one degree of freedom per node, the indices are node
! numbers.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_1.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add4]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add3(obj, irow, icolumn, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: irow
    INTEGER(I4B), INTENT(IN) :: icolumn
    REAL(DFP), INTENT(IN) :: VALUE
    REAL(DFP), INTENT(IN) :: scale
  END SUBROUTINE obj_Add3
END INTERFACE Add

INTERFACE Add_
  MODULE PROCEDURE obj_Add3
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled value to the entry of a node and degree of freedom.
!
! Adds `scale * VALUE` to one matrix entry. The row comes from
! `iNodeNum` and `idof`. The column comes from `jNodeNum` and `jdof`.
!
! If the entry is outside the sparsity pattern, the routine adds nothing.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add3]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add4(obj, iNodeNum, jNodeNum, idof, &
                                  jdof, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    INTEGER(I4B), INTENT(IN) :: idof
    INTEGER(I4B), INTENT(IN) :: jdof
    REAL(DFP), INTENT(IN) :: VALUE
    REAL(DFP), INTENT(IN) :: scale
  END SUBROUTINE obj_Add4
END INTERFACE Add

INTERFACE Add_
  MODULE PROCEDURE obj_Add4
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled scalar to the element block of the matrix.
!
! Adds `scale * VALUE` to every matrix entry that belongs to the element
! block of `nodenum`. The block covers all rows and columns of the
! degrees of freedom of these nodes.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_1.F90)
! - [test 2](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add0]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add5(obj, nodenum, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    REAL(DFP), INTENT(IN) :: VALUE
    REAL(DFP), INTENT(IN) :: scale
  END SUBROUTINE obj_Add5
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled scalar to the element block, with work arrays.
!
! Adds `scale * VALUE` to every matrix entry that belongs to the element
! block of `nodenum`. The block covers all rows and columns of the
! degrees of freedom of these nodes.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices of the block.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_1.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add5]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_5(obj, nodenum, VALUE, scale, &
                                   row, col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! Node numbers
    REAL(DFP), INTENT(IN) :: VALUE
    !! Scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! size of `row` should be `.tdof. obj%csr%idof * size(nodenum)`
    !! size of `col` should be `.tdof. obj%csr%jdof * size(nodenum)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_5
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled matrix to the block of two physical variables.
!
! Adds `scale * VALUE` to the block of `obj` that couples variable
! `ivar` on the nodes `iNodeNum` with variable `jvar` on the nodes
! `jNodeNum`. The rows come from `ivar` and `iNodeNum`. The columns
! come from `jvar` and `jNodeNum`.
!
! `VALUE` has one row per degree of freedom of `ivar` at the nodes of
! `iNodeNum`. It has one column per degree of freedom of `jvar` at the
! nodes of `jNodeNum`. The order follows the storage format of `obj`:
! node by node for `FMT_NODES`, degree of freedom by degree of freedom
! for `FMT_DOF`.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_6]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add6(obj, iNodeNum, jNodeNum, &
                                  ivar, jvar, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add6
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                 Add_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled matrix to the block of two variables, with work
!   arrays.
!
! Adds `scale * VALUE` to the block of `obj` that couples variable
! `ivar` on the nodes `iNodeNum` with variable `jvar` on the nodes
! `jNodeNum`. The rows come from `ivar` and `iNodeNum`. The columns
! come from `jvar` and `jNodeNum`.
!
! `VALUE` has one row per degree of freedom of `ivar` at the nodes of
! `iNodeNum`. It has one column per degree of freedom of `jvar` at the
! nodes of `jNodeNum`. The order follows the storage format of `obj`:
! node by node for `FMT_NODES`, degree of freedom by degree of freedom
! for `FMT_DOF`.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices of the block.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_1.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add6]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_6( &
    obj, iNodeNum, jNodeNum, ivar, jvar, VALUE, scale, row, col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! element matrix
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! `row` must hold all rows of the block, `col` all columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_6
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled value to one entry, given by node, variable and
!   degree of freedom.
!
! Adds `scale * VALUE` to one matrix entry. The row comes from
! `iNodeNum`, `ivar` and `iDOF`. The column comes from `jNodeNum`,
! `jvar` and `jDOF`.
!
! If the entry is outside the sparsity pattern, the routine adds nothing.
!
! @note
! `iDOF` and `jDOF` count the degrees of freedom of the variable `ivar`
! or `jvar`. They start from 1 for each variable.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add3]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add7(obj, iNodeNum, jNodeNum, ivar, &
                                  jvar, iDOF, jDOF, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! row node number
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! column node number
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the row
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the column
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! col degree of freedom
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add7
END INTERFACE Add

INTERFACE Add_
  MODULE PROCEDURE obj_Add7
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled matrix to the entries of one degree of freedom
!   per variable.
!
! Adds `scale * VALUE(i, j)` to the entry whose row comes from
! `iNodeNum(i)`, `ivar` and `iDOF`. The column comes from
! `jNodeNum(j)`, `jvar` and `jDOF`.
!
! `VALUE` has `SIZE(iNodeNum)` rows and `SIZE(jNodeNum)` columns.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_8]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add8(obj, iNodeNum, jNodeNum, ivar, &
                                  jvar, iDOF, jDOF, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! col degree of freedom
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! element matrix, size `SIZE(iNodeNum)` by `SIZE(jNodeNum)`
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add8
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                       Add_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Adds a scaled matrix to the entries of one degree of freedom
!   per variable, with work arrays.
!
! Adds `scale * VALUE(i, j)` to the entry whose row comes from
! `iNodeNum(i)`, `ivar` and `iDOF`. The column comes from
! `jNodeNum(j)`, `jvar` and `jDOF`.
!
! `VALUE` has `SIZE(iNodeNum)` rows and `SIZE(jNodeNum)` columns.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_1.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add8]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_8( &
    obj, iNodeNum, jNodeNum, ivar, jvar, iDOF, jDOF, VALUE, scale, &
    row, col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! col degree of freedom
    REAL(DFP), INTENT(IN) :: VALUE(:, :)
    !! element matrix, size `SIZE(iNodeNum)` by `SIZE(jNodeNum)`
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! `row` needs `SIZE(iNodeNum)` entries, `col` needs `SIZE(jNodeNum)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_8
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled value to one entry, given by node, variable, and
!   space and time components.
!
! Adds `scale * VALUE` to one matrix entry. The row comes from
! `iNodeNum`, `ivar`, `ispacecompo` and `itimecompo`. The column comes
! from `jNodeNum`, `jvar`, `jspacecompo` and `jtimecompo`.
!
! If the entry is outside the sparsity pattern, the routine adds nothing.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_3.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add7]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add9(obj, iNodeNum, jNodeNum, ivar, &
         jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add9
END INTERFACE Add

INTERFACE Add_
  MODULE PROCEDURE obj_Add9
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                            Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block of two physical variables.
!
! Adds `scale * VALUE` to every entry of the block of `obj` that couples
! variable `ivar` on the nodes `iNodeNum` with variable `jvar` on the
! nodes `jNodeNum`. The block covers all degrees of freedom of `ivar`
! and `jvar` at these nodes.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_10]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add10(obj, iNodeNum, jNodeNum, &
                                   ivar, jvar, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add10
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                       Add_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block of two variables, with work
!   arrays.
!
! Adds `scale * VALUE` to every entry of the block of `obj` that couples
! variable `ivar` on the nodes `iNodeNum` with variable `jvar` on the
! nodes `jNodeNum`. The block covers all degrees of freedom of `ivar`
! and `jvar` at these nodes.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices of the block.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_1.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add10]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_10( &
    obj, iNodeNum, jNodeNum, ivar, jvar, VALUE, scale, row, col, nrow, &
    ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! `row` must hold all rows of the block, `col` all columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_10
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the entries of one degree of freedom
!   per variable.
!
! Adds `scale * VALUE` to every entry whose row comes from a node in
! `iNodeNum`, `ivar` and `iDOF`. The column comes from a node in
! `jNodeNum`, `jvar` and `jDOF`.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_11]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add11(obj, iNodeNum, jNodeNum, ivar, &
                                   jvar, iDOF, jDOF, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! col degree of freedom
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add11
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                 Add_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the entries of one degree of freedom
!   per variable, with work arrays.
!
! Adds `scale * VALUE` to every entry whose row comes from a node in
! `iNodeNum`, `ivar` and `iDOF`. The column comes from a node in
! `jNodeNum`, `jvar` and `jDOF`.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_1.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add11]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_11( &
    obj, iNodeNum, jNodeNum, ivar, jvar, iDOF, jDOF, VALUE, scale, &
    row, col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! col degree of freedom
    REAL(DFP), INTENT(IN) :: VALUE
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! `row` needs `SIZE(iNodeNum)` entries, `col` needs `SIZE(jNodeNum)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_11
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block given by node lists and
!   one space and time component.
!
! Adds `scale * VALUE` to every entry of one block of the matrix. The
! rows come from the nodes in `iNodeNum`, `ivar`, `ispacecompo` and
! `itimecompo`. The columns come from the nodes in `jNodeNum`, `jvar`,
! `jspacecompo` and `jtimecompo`.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_3.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_12]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add12(obj, iNodeNum, jNodeNum, ivar, &
         jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add12
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                       Add_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block given by node lists and
!   one space and time component, with work arrays.
!
! Adds `scale * VALUE` to every entry of one block of the matrix. The
! rows come from the nodes in `iNodeNum`, `ivar`, `ispacecompo` and
! `itimecompo`. The columns come from the nodes in `jNodeNum`, `jvar`,
! `jspacecompo` and `jtimecompo`.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add12]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_12( &
    obj, iNodeNum, jNodeNum, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, scale, row, col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! `row` needs `SIZE(iNodeNum)` entries, `col` needs `SIZE(jNodeNum)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_12
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block given by node lists and
!   several time components.
!
! Adds `scale * VALUE` to every entry of one block of the matrix. The
! rows come from the nodes in `iNodeNum`, `ivar`, `ispacecompo` and all
! time components in `itimecompo`. The columns come from the nodes in
! `jNodeNum`, `jvar`, `jspacecompo` and all time components in
! `jtimecompo`.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_3.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_13]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add13(obj, iNodeNum, jNodeNum, ivar, &
         jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add13
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                       Add_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block given by node lists and
!   several time components, with work arrays.
!
! Adds `scale * VALUE` to every entry of one block of the matrix. The
! rows come from the nodes in `iNodeNum`, `ivar`, `ispacecompo` and all
! time components in `itimecompo`. The columns come from the nodes in
! `jNodeNum`, `jvar`, `jspacecompo` and all time components in
! `jtimecompo`.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add13]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_13( &
    obj, iNodeNum, jNodeNum, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, scale, row, col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! `row` needs `SIZE(iNodeNum) * SIZE(itimecompo)` entries
    !! `col` needs `SIZE(jNodeNum) * SIZE(jtimecompo)` entries
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_13
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@addMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block given by node lists and
!   several space components.
!
! Adds `scale * VALUE` to every entry of one block of the matrix. The
! rows come from the nodes in `iNodeNum`, `ivar`, all space components
! in `ispacecompo` and `itimecompo`. The columns come from the nodes in
! `jNodeNum`, `jvar`, all space components in `jspacecompo` and
! `jtimecompo`.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_3.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add_14]]

INTERFACE Add
  MODULE PURE SUBROUTINE obj_Add14(obj, iNodeNum, jNodeNum, ivar,  &
    & jvar, ispacecompo, itimecompo, jspacecompo, jtimecompo, VALUE, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
  END SUBROUTINE obj_Add14
END INTERFACE Add

!----------------------------------------------------------------------------
!                                                                       Add_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-01-17
! summary: Adds a scaled scalar to the block given by node lists and
!   several space components, with work arrays.
!
! Adds `scale * VALUE` to every entry of one block of the matrix. The
! rows come from the nodes in `iNodeNum`, `ivar`, all space components
! in `ispacecompo` and `itimecompo`. The columns come from the nodes in
! `jNodeNum`, `jvar`, all space components in `jspacecompo` and
! `jtimecompo`.
!
! The caller supplies the work arrays `row` and `col`. On return, the
! first `nrow` entries of `row` and the first `ncol` entries of `col`
! hold the row and column indices.
!
! The routine skips positions outside the sparsity pattern.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add__test_2.F90)
!
! See also: [[CSRMatrix_AddMethods:obj_Add14]]

INTERFACE Add_
  MODULE PURE SUBROUTINE obj_Add_14( &
    obj, iNodeNum, jNodeNum, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, scale, row, col, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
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
    !! scalar value to add
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    INTEGER(I4B), INTENT(INOUT) :: row(:), col(:)
    !! Work arrays for the row and column indices
    !! `row` needs `SIZE(iNodeNum) * SIZE(ispacecompo)` entries
    !! `col` needs `SIZE(jNodeNum) * SIZE(jspacecompo)` entries
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of entries written in `row` and `col`
  END SUBROUTINE obj_Add_14
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-16
! summary: Adds a scaled CSR matrix to another CSR matrix.
!
! Computes `obj = obj + scale * VALUE`. Both matrices must have the same
! number of rows and columns.
!
! If `isSameStructure` is true, the routine adds the stored values
! entry by entry. This is only correct when both matrices have the same
! sparsity pattern.
!
! Otherwise, the routine looks up each entry of `VALUE` by its column
! index. If `isSorted` is true, it uses a faster algorithm that needs
! sorted column indices in each row.
!
! Without `isSameStructure`, the pattern of `VALUE` may have entries
! that `obj` does not have. The result then has the union of both
! patterns, and the routine updates the pattern and `nnz` of `obj`.
! The unsorted algorithm puts the new entries at the end of each row,
! so `obj` is then marked as unsorted. The stored positions of the
! diagonal entries are cleared when the pattern changes.
!
! `Add_` is the same routine under another generic name.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/Add_test_4.F90)
!   with the same pattern, called through `Add` and `Add_`
! - [test 2](|base|CSRMatrix/examples/Add_test_5.F90)
!   with different patterns, sorted and unsorted algorithms
! - [test 3](|base|CSRMatrix/examples/Add_test_6.F90)
!   `VALUE` has an entry outside the pattern of `obj`

INTERFACE Add
  MODULE SUBROUTINE obj_Add15(obj, VALUE, scale, isSameStructure, &
                              isSorted)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! matrix that receives the sum
    TYPE(CSRMatrix_), INTENT(IN) :: VALUE
    !! matrix to add to `obj`
    REAL(DFP), INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSameStructure
    !! true if `obj` and `VALUE` have the same sparsity pattern.
    !! Default is `.FALSE.`
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: isSorted
    !! true if each row stores its column indices in increasing order.
    !! Default is `.FALSE.`. Used only if `isSameStructure` is false.
  END SUBROUTINE obj_Add15
END INTERFACE Add

INTERFACE Add_
  MODULE PROCEDURE obj_Add15
END INTERFACE Add_

!----------------------------------------------------------------------------
!                                                             Add@AddMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-17
! summary: Adds a scaled space matrix to one block of a space-time matrix.
!
! Adds `scale * VALUE` to the block of `obj` in block row `itimecompo`
! and block column `jtimecompo`.
!
! In a time-discontinuous finite element method, the tangent matrix is a
! block matrix. Each block has the size of the space matrix. For example,
! the code first assembles the mass and stiffness matrices as space
! matrices. This routine then adds such a matrix to one block of the
! space-time matrix `obj`.
!
! @note
! `obj` must use the storage format `FMT_DOF`.
! @endnote
!
! @note
! The sparsity pattern of `VALUE` must match the pattern of the block.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/AddToSTMatrix_test_1.F90)

INTERFACE AddToSTMatrix
  MODULE PURE SUBROUTINE obj_AddToSTMatrix1( &
    obj, VALUE, itimecompo, jtimecompo, scale)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! space-time matrix, format should be `FMT_DOF`
    TYPE(CSRMatrix_), INTENT(IN) :: VALUE
    !! space matrix
    INTEGER(I4B), INTENT(IN) :: itimecompo, jtimecompo
    !! time components that select the block row and block column
    REAL(DFP), OPTIONAL, INTENT(IN) :: scale
    !! Factor that multiplies `VALUE`. Default is 1.
  END SUBROUTINE obj_AddToSTMatrix1
END INTERFACE AddToSTMatrix

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_AddMethods
