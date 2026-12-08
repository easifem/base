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

MODULE CSRMatrix_SetBlockRowMethods
USE BaseType, ONLY: CSRMatrix_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: SetBlockRow

!----------------------------------------------------------------------------
!                                                     setBlockRow@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 24 July 2021
! summary: Sets one scalar value in a block row of a CSR matrix
!
! Sets every stored entry of row `irow` that lies in the block of column
! variable `jvar` to `VALUE`.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Debug builds check that `irow` and `jvar` are in range and the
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
! - [test 1](|base|CSRMatrix/examples/SetBlockRow_test_1.F90)
! - [test 4](|base|CSRMatrix/examples/SetBlockRow_test_4.F90)
!   with a row that does not store all columns
!
! See also: [[csrMat_setBlockRow2]], [[csrMat_setBlockRow3]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockRow1(obj, jvar, irow, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: jvar
    !! column variable, the block to change
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number in the matrix
    REAL(DFP), INTENT(IN) :: VALUE
    !! value written to each selected entry
  END SUBROUTINE csrMat_setBlockRow1
END INTERFACE

INTERFACE setBlockRow
  MODULE PROCEDURE csrMat_setBlockRow1
END INTERFACE setBlockRow

!----------------------------------------------------------------------------
!                                                     setBlockRow@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 24 July 2021
! summary: Sets a block row of a CSR matrix from a vector
!
! Sets every stored entry of row `irow` that lies in the block of column
! variable `jvar`. An entry in column `j` gets `VALUE(j)`.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Debug builds check that `SIZE(VALUE)` is at least the number of
! columns, that `irow` and `jvar` are in range and the storage format.
! On a failed check they write an error message to `stderr` and return
! without a change.
!
! Changes:
!
! - The debug checks test both bounds and write to `stderr`; the size
!   message is corrected (easifem/base#1020).
!
! Examples
!
! - [test 1](|base|CSRMatrix/examples/SetBlockRow_test_1.F90)
! - [test 4](|base|CSRMatrix/examples/SetBlockRow_test_4.F90)
!   with a row that does not store all columns
!
! See also: [[csrMat_setBlockRow1]], [[csrMat_setBlockRow4]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockRow2(obj, jvar, irow, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: jvar
    !! column variable, the block to change
    INTEGER(I4B), INTENT(IN) :: irow
    !! row number in the matrix
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! row values, indexed by column number
    !! `SIZE(VALUE)` should cover all columns of the matrix
  END SUBROUTINE csrMat_setBlockRow2
END INTERFACE

INTERFACE setBlockRow
  MODULE PROCEDURE csrMat_setBlockRow2
END INTERFACE setBlockRow

!----------------------------------------------------------------------------
!                                                     setBlockRow@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 24 July 2021
! summary: Sets one scalar value in a block row, chosen by node and dof
!
! Finds the matrix row of degree of freedom `idof` of variable `ivar` at
! node `nodenum`. Then sets every stored entry of that row in the block
! of column variable `jvar` to `VALUE`.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetBlockRow_test_2.F90)
!
! See also: [[csrMat_setBlockRow1]], [[csrMat_setBlockRow4]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockRow3(obj, ivar, jvar, nodenum, idof, &
    & VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! row variable
    INTEGER(I4B), INTENT(IN) :: jvar
    !! column variable, the block to change
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value written to each selected entry
  END SUBROUTINE csrMat_setBlockRow3
END INTERFACE

INTERFACE setBlockRow
  MODULE PROCEDURE csrMat_setBlockRow3
END INTERFACE setBlockRow

!----------------------------------------------------------------------------
!                                                     setBlockRow@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 24 July 2021
! summary: Sets a block row from a vector, chosen by node and dof
!
! Finds the matrix row of degree of freedom `idof` of variable `ivar` at
! node `nodenum`. Then sets every stored entry of that row in the block
! of column variable `jvar`. An entry in column `j` gets `VALUE(j)`.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Examples
!
! - [test 2](|base|CSRMatrix/examples/SetBlockRow_test_2.F90)
!
! See also: [[csrMat_setBlockRow2]], [[csrMat_setBlockRow3]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockRow4(obj, ivar, jvar, nodenum, idof, &
    & VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! row variable
    INTEGER(I4B), INTENT(IN) :: jvar
    !! column variable, the block to change
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: idof
    !! local degree of freedom of `ivar`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! row values, indexed by column number
    !! `SIZE(VALUE)` should cover all columns of the matrix
  END SUBROUTINE csrMat_setBlockRow4
END INTERFACE

INTERFACE setBlockRow
  MODULE PROCEDURE csrMat_setBlockRow4
END INTERFACE setBlockRow

!----------------------------------------------------------------------------
!                                                     setBlockRow@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 24 July 2021
! summary: Sets one scalar value in a block row, chosen by space and time
!
! Finds the matrix row of variable `ivar` at node `nodenum` for the space
! component `spacecompo` and time component `timecompo`. Then sets every
! stored entry of that row in the block of column variable `jvar` to
! `VALUE`.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetBlockRow_test_3.F90)
!
! See also: [[csrMat_setBlockRow1]], [[csrMat_setBlockRow6]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockRow5(obj, ivar, jvar, nodenum, spacecompo,&
    & timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! row variable
    INTEGER(I4B), INTENT(IN) :: jvar
    !! column variable, the block to change
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `ivar`
    REAL(DFP), INTENT(IN) :: VALUE
    !! value written to each selected entry
  END SUBROUTINE csrMat_setBlockRow5
END INTERFACE

INTERFACE setBlockRow
  MODULE PROCEDURE csrMat_setBlockRow5
END INTERFACE setBlockRow

!----------------------------------------------------------------------------
!                                                     setBlockRow@setMethod
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 24 July 2021
! summary: Sets a block row from a vector, chosen by space and time
!
! Finds the matrix row of variable `ivar` at node `nodenum` for the space
! component `spacecompo` and time component `timecompo`. Then sets every
! stored entry of that row in the block of column variable `jvar`. An
! entry in column `j` gets `VALUE(j)`.
!
! @note
! The matrix must use the `FMT_DOF` storage format.
! @endnote
!
! Examples
!
! - [test 3](|base|CSRMatrix/examples/SetBlockRow_test_3.F90)
!
! See also: [[csrMat_setBlockRow2]], [[csrMat_setBlockRow5]]

INTERFACE
  MODULE SUBROUTINE csrMat_setBlockRow6(obj, ivar, jvar, nodenum, spacecompo,&
    & timecompo, VALUE)
    TYPE(CSRMatrix_), INTENT(INOUT) :: obj
    !! the sparse matrix
    INTEGER(I4B), INTENT(IN) :: ivar
    !! row variable
    INTEGER(I4B), INTENT(IN) :: jvar
    !! column variable, the block to change
    INTEGER(I4B), INTENT(IN) :: nodenum
    !! node number
    INTEGER(I4B), INTENT(IN) :: spacecompo
    !! space component of `ivar`
    INTEGER(I4B), INTENT(IN) :: timecompo
    !! time component of `ivar`
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! row values, indexed by column number
    !! `SIZE(VALUE)` should cover all columns of the matrix
  END SUBROUTINE csrMat_setBlockRow6
END INTERFACE

INTERFACE setBlockRow
  MODULE PROCEDURE csrMat_setBlockRow6
END INTERFACE setBlockRow

END MODULE CSRMatrix_SetBlockRowMethods
