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

MODULE CSRMatrix_GetMethods
USE GlobalData, ONLY: I4B, DFP, LGT
USE BaseType, ONLY: CSRMatrix_, DOF_
IMPLICIT NONE
PRIVATE

PUBLIC :: GetStorageFMT
PUBLIC :: OPERATOR(.storageFMT.)
PUBLIC :: OPERATOR(.MatrixProp.)
PUBLIC :: GetMatrixProp
PUBLIC :: GetDOFPointer
PUBLIC :: isSquare
PUBLIC :: isRectangle
PUBLIC :: GetColIndex
PUBLIC :: GetColNumber
PUBLIC :: OPERATOR(.startColumn.)
PUBLIC :: OPERATOR(.endColumn.)
PUBLIC :: GetSingleValue
PUBLIC :: Get
PUBLIC :: GetIA
PUBLIC :: GetJA
PUBLIC :: GetValue
PUBLIC :: GetBandwidth
PUBLIC :: GetMaxNNZ

!----------------------------------------------------------------------------
!                                                                       GetIA
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get entry in IA
!
! Returns the `irow`-th entry of the `IA` array of the sparsity pattern.
! `IA` holds the start position of each row in `JA` and in the values.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetIA_test_1.F90)
!
! See also: [[obj_GetJA]]

INTERFACE
  MODULE PURE FUNCTION obj_GetIA(obj, irow) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! position in `IA`, from 1 to the number of rows plus 1
    INTEGER(I4B) :: ans
    !! entry `IA(irow)`
  END FUNCTION obj_GetIA
END INTERFACE

INTERFACE GetIA
  MODULE PROCEDURE obj_GetIA
END INTERFACE GetIA

!----------------------------------------------------------------------------
!                                                                      GetJA
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get entry in JA
!
! Returns the `indx`-th entry of the `JA` array of the sparsity pattern.
! `JA` holds the column number of each stored value.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetIA_test_1.F90)
!
! See also: [[obj_GetIA]], [[obj_GetColNumber]]

INTERFACE
  MODULE PURE FUNCTION obj_GetJA(obj, indx) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: indx
    !! position in `JA`
    INTEGER(I4B) :: ans
    !! entry `JA(indx)`
  END FUNCTION obj_GetJA
END INTERFACE

INTERFACE GetJA
  MODULE PROCEDURE obj_GetJA
END INTERFACE GetJA

!----------------------------------------------------------------------------
!                                                              GetSingleValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-14
! summary:  Get single value
!
! Returns the stored value at position `indx` in the value array of
! the matrix. The position is not a row or column number.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSingleValue_test_1.F90)
!
! See also: [[obj_GetSeveralValue]]

INTERFACE
  MODULE PURE FUNCTION obj_GetSingleValue(obj, indx) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: indx
    !! position in the value array
    REAL(DFP) :: ans
    !! stored value at `indx`
  END FUNCTION obj_GetSingleValue
END INTERFACE

INTERFACE Get
  MODULE PROCEDURE obj_GetSingleValue
END INTERFACE Get

INTERFACE GetSingleValue
  MODULE PROCEDURE obj_GetSingleValue
END INTERFACE GetSingleValue

!----------------------------------------------------------------------------
!                                                              GetSingleValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-14
! summary:  Get several values
!
! Returns the stored values at the positions listed in `indx`.
! The positions refer to the value array of the matrix.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSingleValue_test_1.F90)
!
! See also: [[obj_GetSingleValue]]

INTERFACE
  MODULE PURE FUNCTION obj_GetSeveralValue(obj, indx) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! positions in the value array
    REAL(DFP) :: ans(SIZE(indx))
    !! stored values, `ans(ii)` is the value at `indx(ii)`
  END FUNCTION obj_GetSeveralValue
END INTERFACE

INTERFACE Get
  MODULE PROCEDURE obj_GetSeveralValue
END INTERFACE Get

!----------------------------------------------------------------------------
!                                                  GetStorageFMT
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get the storage format of the row or column DOF
!
! Returns the storage format of the row degrees of freedom if `i` is 1.
! For any other `i`, it returns the format of the column degrees of
! freedom.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetStorageFMT_test_1.F90)
!
! See also: [[obj_GetDOFPointer]]

INTERFACE
  MODULE PURE FUNCTION obj_GetStorageFMT(obj, i) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: i
    !! 1 for the row DOF, any other value for the column DOF
    INTEGER(I4B) :: ans
    !! storage format
  END FUNCTION obj_GetStorageFMT
END INTERFACE

INTERFACE GetStorageFMT
  MODULE PROCEDURE obj_GetStorageFMT
END INTERFACE GetStorageFMT

INTERFACE OPERATOR(.StorageFMT.)
  MODULE PROCEDURE obj_GetStorageFMT
END INTERFACE OPERATOR(.StorageFMT.)

!----------------------------------------------------------------------------
!                                                   GetMatrixProp
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get the matrix property
!
! Returns the property string `obj%matrixProp` of the matrix.
! The result is a string of length 20.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetStorageFMT_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION obj_GetMatrixProp(obj) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    CHARACTER(20) :: ans
    !! value of `obj%matrixProp`
  END FUNCTION obj_GetMatrixProp
END INTERFACE

INTERFACE GetMatrixProp
  MODULE PROCEDURE obj_GetMatrixProp
END INTERFACE GetMatrixProp

INTERFACE OPERATOR(.MatrixProp.)
  MODULE PROCEDURE obj_GetMatrixProp
END INTERFACE OPERATOR(.MatrixProp.)

!----------------------------------------------------------------------------
!                                                  GetDOFPointer
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get a pointer to the row or column DOF
!
! Returns a pointer to the row degrees of freedom if `i` is 1.
! For any other `i`, it points to the column degrees of freedom.
!
! @note
! The pointer refers to data inside `obj`. Do not deallocate it.
! @endnote
!
! @warning
! The actual argument `obj` must have the `TARGET` (or `POINTER`)
! attribute. Otherwise the pointer is undefined after the call. A dummy
! argument without `TARGET` is not enough, so do not call this function
! from a routine that receives `obj` as a plain dummy argument; use
! `obj%csr%idof` or `obj%csr%jdof` there.
!
! `obj` is `INTENT(IN)`. Use the pointer only to read the DOF object.
! Do not change the DOF object through it.
! @endwarning
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetStorageFMT_test_1.F90)
!
! See also: [[obj_GetStorageFMT]]

INTERFACE
  MODULE FUNCTION obj_GetDOFPointer(obj, i) RESULT(ans)
    TYPE(CSRMatrix_), TARGET, INTENT(IN) :: obj
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: i
    !! 1 for the row DOF, any other value for the column DOF
    CLASS(DOF_), POINTER :: ans
    !! pointer to the selected DOF object
  END FUNCTION obj_GetDOFPointer
END INTERFACE

INTERFACE GetDOFPointer
  MODULE PROCEDURE obj_GetDOFPointer
END INTERFACE GetDOFPointer

!----------------------------------------------------------------------------
!                                                          isSquare
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Check if the matrix is square
!
! Returns `.TRUE.` if the number of rows equals the number of columns.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/IsSquare_test_1.F90)
!
! See also: [[obj_IsRectangle]]

INTERFACE
  MODULE PURE FUNCTION obj_IsSquare(obj) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the matrix is square
  END FUNCTION obj_IsSquare
END INTERFACE

INTERFACE IsSquare
  MODULE PROCEDURE obj_IsSquare
END INTERFACE IsSquare

!----------------------------------------------------------------------------
!                                                                isRectangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Check if the matrix is rectangular
!
! Returns `.TRUE.` if the number of rows differs from the number of
! columns.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/IsSquare_test_1.F90)
!
! See also: [[obj_IsSquare]]

INTERFACE
  MODULE PURE FUNCTION obj_IsRectangle(obj) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the matrix is not square
  END FUNCTION obj_IsRectangle
END INTERFACE

INTERFACE isRectangle
  MODULE PROCEDURE obj_IsRectangle
END INTERFACE isRectangle

!----------------------------------------------------------------------------
!                                                                GetColNumber
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get the column number from JA.
!
! Returns the column number stored at position `indx` of `JA`.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetIA_test_1.F90)
!
! See also: [[obj_GetJA]]

INTERFACE
  MODULE PURE FUNCTION obj_GetColNumber(obj, indx) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! CSR matrix
    INTEGER(I4B), INTENT(IN) :: indx
    !! position in `JA`
    INTEGER(I4B) :: ans
    !! column number of the entry
  END FUNCTION obj_GetColNumber
END INTERFACE

INTERFACE GetColNumber
  MODULE PROCEDURE obj_GetColNumber
END INTERFACE GetColNumber

!----------------------------------------------------------------------------
!                                                     GetColIndex
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get the starting and ending column index of a row
!
! Returns the positions of the first and last stored entry of row `irow`.
! The positions index the arrays `obj%csr%JA` and `obj%A`.
!
! Returns:
!   ans : INTEGER(I4B) - `ans(1)` is the start, `ans(2)` is the end
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetIA_test_1.F90)
!
! See also: [[obj_StartColumn]], [[obj_EndColumn]]

INTERFACE
  MODULE PURE FUNCTION obj_GetColIndex(obj, irow) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number
    INTEGER(I4B) :: ans(2)
    !! start and end position of the entries of row `irow`
  END FUNCTION obj_GetColIndex
END INTERFACE

INTERFACE GetColIndex
  MODULE PROCEDURE obj_GetColIndex
END INTERFACE GetColIndex

!----------------------------------------------------------------------------
!                                                     startColumn
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get the starting column index of a row
!
! Returns the position of the first stored entry of row `irow`.
! It is available as the operator `.StartColumn.`.
!
! Returns:
!   ans : INTEGER(I4B) - start position in `obj%csr%JA` and `obj%A`
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetIA_test_1.F90)
!
! See also: [[obj_GetColIndex]], [[obj_EndColumn]]

INTERFACE
  MODULE PURE FUNCTION obj_StartColumn(obj, irow) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number
    INTEGER(I4B) :: ans
    !! start position of the entries of row `irow`
  END FUNCTION obj_StartColumn
END INTERFACE

INTERFACE OPERATOR(.StartColumn.)
  MODULE PROCEDURE obj_StartColumn
END INTERFACE OPERATOR(.StartColumn.)

!----------------------------------------------------------------------------
!                                                        endColumn
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-14
! summary:  Get the ending column index of a row
!
! Returns the position of the last stored entry of row `irow`.
! It is available as the operator `.EndColumn.`.
!
! Returns:
!   ans : INTEGER(I4B) - end position in `obj%csr%JA` and `obj%A`
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetIA_test_1.F90)
!
! See also: [[obj_GetColIndex]], [[obj_StartColumn]]

INTERFACE
  MODULE PURE FUNCTION obj_EndColumn(obj, irow) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number
    INTEGER(I4B) :: ans
    !! end position of the entries of row `irow`
  END FUNCTION obj_EndColumn
END INTERFACE

INTERFACE OPERATOR(.EndColumn.)
  MODULE PROCEDURE obj_EndColumn
END INTERFACE OPERATOR(.EndColumn.)

!----------------------------------------------------------------------------
!                                                            Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-23
! summary: Get the submatrix of a list of nodes, as an element matrix
!
! Copies the entries of the rows and columns of `nodenum` into `VALUE`.
! In symbols, `VALUE = obj(nodenum, nodenum)`.
! Usually `VALUE` is an element matrix.
!
! The routine first sets `VALUE(1:nrow, 1:ncol)` to zero.
! Entries that are not stored in the sparse matrix stay zero.
!
! @note
! `VALUE` must be at least `nrow` by `ncol`, where both equal
! `SIZE(nodenum)` times the total number of degrees of freedom.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetValue_test_2.F90)
!
! See also: [[obj_Get1]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get0(obj, nodenum, VALUE, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, used for both rows and columns
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! the submatrix in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get0
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get0
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                            Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Get the submatrix of a list of nodes in a chosen storage format
!
! Copies the entries of the rows and columns of `nodenum` into `VALUE`.
! In symbols, `VALUE = obj(nodenum, nodenum)`.
! Usually `VALUE` is an element matrix.
!
! The argument `storageFMT` sets the storage format of `VALUE`.
! It is `FMT_NODES` or `FMT_DOF`; any other value acts as `FMT_DOF`.
! With `FMT_NODES`, the rows (and columns) of `VALUE` go node by node.
! With `FMT_DOF`, they go degree of freedom by degree of freedom.
! The storage format of `obj` does not matter.
!
! The rows use the row DOF object of `obj`. The columns use the column
! DOF object. The two can have different numbers of degrees of freedom
! and different storage formats.
!
! Entries that are not stored in the sparse matrix are zero.
!
! @note
! `nrow` is `SIZE(nodenum)` times the total number of degrees of
! freedom of the rows. `ncol` is `SIZE(nodenum)` times that of the
! columns. `VALUE` must be at least `nrow` by `ncol`.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetValue_test_2.F90)
! - [test 6](|base|CSRMatrix/examples/GetValue_test_6.F90)
!   rows and columns with different numbers of degrees of freedom
!
! See also: [[obj_Get0]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get1(obj, nodenum, storageFMT, VALUE, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: nodenum(:)
    !! node numbers, used for both rows and columns
    INTEGER(I4B), INTENT(IN) :: storageFMT
    !! storage format of `VALUE`: `FMT_NODES` or `FMT_DOF`
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! the submatrix in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get1
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get1
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-22
! summary: Get a single entry of the sparse matrix by row and column
!
! Returns the entry at row `irow` and column `icolumn`.
! The indices are global row and column numbers of the matrix.
! They are not node numbers.
!
! If the entry is not stored, `VALUE` is zero.
!
! @warning
! General users should avoid this routine.
! You must know the order of the degrees of freedom.
! With one degree of freedom, the indices equal the node numbers.
! Otherwise, prefer [[obj_Get3]] or [[obj_Get5]].
! @endwarning
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetValue_test_1.F90)
! - [test 5](|base|CSRMatrix/examples/GetValue_test_5.F90)
!
! See also: [[obj_Get3]], [[obj_Get5]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get2(obj, irow, icolumn, VALUE)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow
    !! row index
    INTEGER(I4B), INTENT(IN) :: icolumn
    !! column index
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! the entry; zero if it is not stored
  END SUBROUTINE obj_Get2
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get2
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-23
! summary:  Get a single entry by node numbers and degrees of freedom
!
! Returns the entry at row (`iNodeNum`, `iDOF`) and column
! (`jNodeNum`, `jDOF`).
! If the entry is not stored, `VALUE` is zero.
!
! @note
! General users should prefer this routine over [[obj_Get2]].
! @endnote
!
! @note
! `iDOF` and `jDOF` count continuously over all physical variables.
! For the second and later variables, they do not start from 1.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/GetValue_test_2.F90)
!
! See also: [[obj_Get2]], [[obj_Get5]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get3( &
    obj, iNodeNum, jNodeNum, iDOF, jDOF, VALUE)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum
    !! row node number
    INTEGER(I4B), INTENT(IN) :: jNodeNum
    !! column node number
    INTEGER(I4B), INTENT(IN) :: iDOF
    !! row degree of freedom
    INTEGER(I4B), INTENT(IN) :: jDOF
    !! column degree of freedom
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! the entry; zero if it is not stored
  END SUBROUTINE obj_Get3
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get3
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary: Get a block of a block sparse matrix by physical variables
!
! Copies the entries of the rows of `iNodeNum` in variable `ivar` and the
! columns of `jNodeNum` in variable `jvar` into `VALUE`.
! It uses all degrees of freedom of both variables.
!
! @note
! The rows and columns of `VALUE` follow the storage format of the
! row and column DOF objects of `obj` (`FMT_NODES` or `FMT_DOF`).
! @endnote
!
! @note
! `VALUE` must be at least `nrow` by `ncol`.
! This routine does not change `VALUE` outside this range.
! An entry that is not stored gives zero in `VALUE`.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetValue_test_3.F90)
!
! See also: [[obj_Get6]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get4( &
    obj, iNodeNum, jNodeNum, ivar, jvar, VALUE, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block sparse matrix
    INTEGER(I4B), INTENT(IN) :: iNodeNum(:)
    !! row node numbers
    INTEGER(I4B), INTENT(IN) :: jNodeNum(:)
    !! column node numbers
    INTEGER(I4B), INTENT(IN) :: ivar
    !! physical variable of the rows
    INTEGER(I4B), INTENT(IN) :: jvar
    !! physical variable of the columns
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! the block in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get4
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get4
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary:  Get a single entry of a block matrix by variable and dof
!
! Returns the entry at row (`iNodeNum`, `ivar`, `iDOF`) and column
! (`jNodeNum`, `jvar`, `jDOF`).
! If the entry is not stored, `VALUE` is zero.
!
! @note
! General users should prefer this routine over [[obj_Get2]].
! @endnote
!
! @note
! `iDOF` and `jDOF` count the degrees of freedom of the physical
! variable `ivar` and `jvar`, not of the whole matrix.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetValue_test_3.F90)
!
! See also: [[obj_Get2]], [[obj_Get3]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get5( &
    obj, iNodeNum, jNodeNum, ivar, jvar, iDOF, jDOF, VALUE)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block sparse matrix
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
    !! column degree of freedom
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! the entry; zero if it is not stored
  END SUBROUTINE obj_Get5
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get5
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary:  Get a block of a block matrix for one dof of each variable
!
! Copies the entries of the rows of `iNodeNum` for degree of freedom
! `iDOF` of variable `ivar` into `VALUE`.
! The columns are those of `jNodeNum` for degree of freedom `jDOF` of
! variable `jvar`.
!
! @note
! `VALUE` must be at least `nrow` by `ncol`.
! This routine does not change `VALUE` outside this range.
! An entry that is not stored gives zero in `VALUE`.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetValue_test_3.F90)
!
! See also: [[obj_Get4]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get6( &
    obj, iNodeNum, jNodeNum, ivar, jvar, iDOF, jDOF, VALUE, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block sparse matrix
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
    !! column degree of freedom
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! the block in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get6
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get6
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary: Get a single entry by variable, space and time component
!
! Returns the entry at the row that `iNodeNum`, `ivar`, `ispacecompo`
! and `itimecompo` select.
! `jNodeNum`, `jvar`, `jspacecompo` and `jtimecompo` select the column.
! If the entry is not stored, `VALUE` is zero.
!
! @note
! General users should prefer this routine over [[obj_Get2]].
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetValue_test_3.F90)
!
! See also: [[obj_Get5]], [[obj_Get9]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get7( &
    obj, iNodeNum, jNodeNum, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block sparse matrix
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
    REAL(DFP), INTENT(INOUT) :: VALUE
    !! the entry; zero if it is not stored
  END SUBROUTINE obj_Get7
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get7
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                        Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary: Copy one block of a CSR matrix into another CSR matrix
!
! Copies one block of `obj1` into one block of `obj2`.
! The arguments that end in `1` select the block of `obj1`.
! The arguments that end in `2` select the block of `obj2`.
! Every option that is absent defaults to 1.
!
! The row block of `obj1` and `obj2` must have the same number of nodes.
! The same holds for the column block. Otherwise the routine sets
! `ierr = 1` and returns without changing `obj2`. A debug build also
! writes an error message.
!
! Changes:
!   - 2026-12-08: a size mismatch gives `ierr = 1`. Before, `ierr` was
!     always 0 and the copy read outside the block, easifem/base#1019
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetValue_test_4.F90)
! - [test 7](|base|CSRMatrix/examples/GetValue_test_7.F90)
!   blocks of a different size give `ierr = 1`
!
! See also: [[CSR2CSR_Get_Master]]

INTERFACE
  MODULE SUBROUTINE obj_Get8( &
    obj1, obj2, ivar1, jvar1, ispacecompo1, jspacecompo1, itimecompo1, &
    jtimecompo1, ivar2, jvar2, ispacecompo2, jspacecompo2, itimecompo2, &
    jtimecompo2, ierr)
    TYPE(CSRMatrix_), INTENT(IN) :: obj1
    !! master object
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj2
    !! slave object
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar1
    !! row physical variable obj1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: jvar1
    !! col physical variable obj1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ispacecompo1
    !! row space component obj1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: itimecompo1
    !! row time component obj1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: jspacecompo1
    !! col space component obj1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: jtimecompo1
    !! col time component obj1
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ivar2
    !! row physical variable obj2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: jvar2
    !! col physical variable obj2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: ispacecompo2
    !! row space component obj2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: itimecompo2
    !! row time component obj2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: jspacecompo2
    !! col space component obj2
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: jtimecompo2
    !! col time component obj2
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: ierr
    !! 0 on success, 1 if the blocks have a different size
  END SUBROUTINE obj_Get8
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get8
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary: Get a block by variable, space component and time component
!
! Copies the entries of the rows of `iNodeNum` and the columns of
! `jNodeNum` into `VALUE`.
! The rows belong to variable `ivar`, space component `ispacecompo` and
! time component `itimecompo`.
! The columns belong to variable `jvar`, space component `jspacecompo`
! and time component `jtimecompo`.
!
! @note
! `VALUE` must be at least `nrow` by `ncol`.
! This routine does not change `VALUE` outside this range.
! An entry that is not stored gives zero in `VALUE`.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/GetValue_test_3.F90)
!
! See also: [[obj_Get4]], [[obj_Get7]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get9( &
    obj, iNodeNum, jNodeNum, ivar, jvar, ispacecompo, itimecompo, &
    jspacecompo, jtimecompo, VALUE, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! block sparse matrix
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
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! the block in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get9
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get9
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary: Get a block of entries by lists of row and column numbers
!
! Copies the entries at the rows `irow` and the columns `icolumn` into
! `VALUE`.
! The entry (`irow(ii)`, `icolumn(jj)`) goes to `VALUE(ii, jj)`.
! The row and column numbers are global indices of the matrix.
!
! @note
! `VALUE` must be at least `nrow` by `ncol`.
! This routine does not change `VALUE` outside this range.
! @endnote
!
! @note
! An entry that is not stored gives zero in `VALUE`.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetValue_test_1.F90)
! - [test 5](|base|CSRMatrix/examples/GetValue_test_5.F90)
!
! See also: [[obj_Get2]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get10(obj, irow, icolumn, VALUE, nrow, ncol)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: irow(:)
    !! row numbers
    INTEGER(I4B), INTENT(IN) :: icolumn(:)
    !! column numbers
    REAL(DFP), INTENT(INOUT) :: VALUE(:, :)
    !! the block in `VALUE(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `VALUE`
  END SUBROUTINE obj_Get10
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get10
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                                       Get
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-12-23
! summary: Copy one block of a CSR matrix into another CSR matrix
!
! Copies a block of `obj1` into `obj2`.
! The block of `obj1` has row degree of freedom `idof1` and column degree
! of freedom `jdof1`.
! It goes to row degree of freedom `idof2` and column degree of freedom
! `jdof2` of `obj2`.
! The block covers the nodes `1:tNodes1` in rows and `1:tNodes2` in
! columns.
!
! Examples
!
! - [test 4](|base|CSRMatrix/examples/GetValue_test_4.F90)
!
! See also: [[obj_Get8]]

INTERFACE
  MODULE SUBROUTINE CSR2CSR_Get_Master( &
    obj1, obj2, idof1, jdof1, idof2, jdof2, tNodes1, tNodes2)
    TYPE(CSRMatrix_), INTENT(IN) :: obj1
    !! source matrix
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj2
    !! target matrix
    INTEGER(I4B), INTENT(IN) :: idof1
    !! row degree of freedom of the block in `obj1`
    INTEGER(I4B), INTENT(IN) :: jdof1
    !! column degree of freedom of the block in `obj1`
    INTEGER(I4B), INTENT(IN) :: idof2
    !! row degree of freedom of the block in `obj2`
    INTEGER(I4B), INTENT(IN) :: jdof2
    !! column degree of freedom of the block in `obj2`
    INTEGER(I4B), INTENT(IN) :: tNodes1
    !! number of nodes in the rows of the block
    INTEGER(I4B), INTENT(IN) :: tNodes2
    !! number of nodes in the columns of the block
  END SUBROUTINE CSR2CSR_Get_Master
END INTERFACE

!----------------------------------------------------------------------------
!                                                              GetSingleValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-14
! summary:  Get one stored value by its position in the value array
!
! Copies the stored value at position `indx` into `ans`.
! The position is an index into the array of stored values of `obj`.
! It is not a row or column number.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSingleValue_test_1.F90)
!
! See also: [[obj_Get12]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get11(obj, indx, ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: indx
    !! position in the array of stored values
    REAL(DFP), INTENT(INOUT) :: ans
    !! the value at position `indx`
  END SUBROUTINE obj_Get11
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get11
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                              GetSingleValue
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-12-14
! summary:  Get several stored values by their position in the value array
!
! Copies the stored values at the positions `indx` into `ans`.
! A position is an index into the array of stored values of `obj`.
! It is not a row or column number.
!
! @note
! `ans` must be at least as long as `indx`.
! This routine does not change `ans(tsize+1:)`.
! @endnote
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetSingleValue_test_1.F90)
!
! See also: [[obj_Get11]]

INTERFACE
  MODULE PURE SUBROUTINE obj_Get12(obj, indx, ans, tsize)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: indx(:)
    !! positions in the array of stored values
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! the values in `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values copied, equal to `SIZE(indx)`
  END SUBROUTINE obj_Get12
END INTERFACE

INTERFACE GetValue
  MODULE PROCEDURE obj_Get12
END INTERFACE GetValue

!----------------------------------------------------------------------------
!                                                     GetBandwidth@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Gets the lower and upper bandwidth of a sparse matrix
!
! Finds how far the stored entries are from the main diagonal. The matrix
! can be rectangular, and the columns of a row can be in any order.
!
! A stored entry counts even if its value is zero.
!
! `ml` is negative if all entries are above the main diagonal. `mu` is
! negative if all entries are below it. Both are 0 for a matrix without
! entries.
!
! Formula:
!
! $$ m_l = \max (i - j), \quad m_u = \max (j - i) $$
!
! Here $i$ is the row and $j$ is the column of a stored entry.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetBandwidth_test_1.F90)
!
! See also: [[CSRMatrix_GetMethods:obj_GetMaxNNZ]], [[CSRGetBandwidth]]

INTERFACE GetBandwidth
  MODULE PURE SUBROUTINE obj_GetBandwidth(obj, ml, mu)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(OUT) :: ml
    !! lower bandwidth, the largest `i - j` of the stored entries
    INTEGER(I4B), INTENT(OUT) :: mu
    !! upper bandwidth, the largest `j - i` of the stored entries
  END SUBROUTINE obj_GetBandwidth
END INTERFACE GetBandwidth

!----------------------------------------------------------------------------
!                                                        GetMaxNNZ@GetMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Returns the largest number of stored entries in a row or column
!
! Counts the stored entries of each row or each column, and returns the
! largest count. A stored entry counts even if its value is zero.
!
! The result is 0 for a matrix without entries.
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/GetMaxNNZ_test_1.F90)
!
! See also: [[CSRMatrix_GetMethods:obj_GetBandwidth]],
! [[CSRMatrix_GetRowMethods:obj_GetCompactRow_]]

INTERFACE GetMaxNNZ
  MODULE PURE FUNCTION obj_GetMaxNNZ(obj, dims) RESULT(ans)
    TYPE(CSRMatrix_), INTENT(IN) :: obj
    !! sparse matrix
    INTEGER(I4B), INTENT(IN) :: dims
    !! 1 for rows, any other value for columns
    INTEGER(I4B) :: ans
    !! largest number of stored entries in a row or column
  END FUNCTION obj_GetMaxNNZ
END INTERFACE GetMaxNNZ

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE CSRMatrix_GetMethods
