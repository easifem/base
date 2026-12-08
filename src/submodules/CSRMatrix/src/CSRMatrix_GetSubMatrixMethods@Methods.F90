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

SUBMODULE(CSRMatrix_GetSubMatrixMethods) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE CSRMatrix_Method, ONLY: CSRMatrix_GetColIndex => GetColIndex
USE CSRMatrix_Method, ONLY: CSRMatrix_GetColNumber => GetColNumber
USE CSRMatrix_Method, ONLY: CSRMatrix_Size => SIZE
USE CSRMatrix_Method, ONLY: CSRMatrix_GetSingleValue => GetSingleValue
USE CSRMatrix_Method, ONLY: CSRMatrix_SetIA => SetIA
USE CSRMatrix_Method, ONLY: CSRMatrix_SetJA => SetJA
USE CSRMatrix_Method, ONLY: CSRMatrix_SetSingleValue => SetSingleValue
USE CSRMatrix_Method, ONLY: CSRMatrix_GetValue => GetValue
USE CSRMatrix_Method, ONLY: CSRMatrix_Initiate => Initiate
USE CSRSparsity_Method, ONLY: CSR_GetColNumber => GetColNumber
USE Display_Method, ONLY: ToString
USE ReallocateUtility, ONLY: Reallocate

IMPLICIT NONE

CHARACTER(*), PARAMETER :: modName="CSRMatrix_GetSubMatrixMethods@Methods.F90"

CONTAINS

!----------------------------------------------------------------------------
!                                                            GetSubMatrixNNZ
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSubMatrixNNZ
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSubMatrixNNZ()"
LOGICAL(LGT) :: isok
#endif

INTEGER(I4B) :: nrow, ncol, ii, nn, irow, colIndx(2), icol, jj

nrow = CSRMatrix_Size(obj, 1)
ncol = CSRMatrix_Size(obj, 2)

#ifdef DEBUG_VER
isok = SIZE(selectCol) .GE. ncol
CALL AssertError1( &
  isok, myName, modName, __LINE__, "SIZE(selectCol) = "// &
  ToString(SIZE(selectCol))//" is less than ncol = "//ToString(ncol))
#endif

selectCol(1:ncol) = math%no

nn = SIZE(cols)
DO ii = 1, nn
  jj = cols(ii)

#ifdef DEBUG_VER
  isok = jj .LE. ncol
  CALL AssertError1( &
    isok, myName, modName, __LINE__, "Error cols( "//ToString(ii)// &
    ") is greater than ncol = "//ToString(ncol))

  isok = jj .GE. 1
  CALL AssertError1( &
    isok, myName, modName, __LINE__, "Error cols( "//ToString(ii)// &
    ") = "//ToString(jj)//" is less than 1")
#endif

  selectCol(jj) = math%yes
END DO

ans = 0
DO irow = 1, nrow
  colIndx = CSRMatrix_GetColIndex(obj=obj, irow=irow)
  DO ii = colIndx(1), colIndx(2)
    icol = CSRMatrix_GetColNumber(obj, ii)
    IF (selectCol(icol)) ans = ans + 1
  END DO
END DO
END PROCEDURE obj_GetSubMatrixNNZ

!----------------------------------------------------------------------------
!                                                               GetSubMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSubMatrix1
LOGICAL(LGT), ALLOCATABLE :: selectCol(:)
INTEGER(I4B) :: submat_nnz
CALL Reallocate(selectCol, CSRMatrix_Size(obj, 2))
CALL GetSubMatrixNNZ(obj=obj, cols=cols, selectCol=selectCol, &
                     ans=submat_nnz)
CALL Reallocate(subIndices, submat_nnz)
! the count is known: fill the submatrix without counting again
CALL FillSubMatrix(obj=obj, selectCol=selectCol, submat_nnz=submat_nnz, &
                   submat=submat, subIndices=subIndices)
IF (ALLOCATED(selectCol)) DEALLOCATE (selectCol)
END PROCEDURE obj_GetSubMatrix1

!----------------------------------------------------------------------------
!                                                             GetSubMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSubMatrix_1
CALL GetSubMatrixNNZ(obj=obj, cols=cols, selectCol=selectCol, ans=tsize)
CALL FillSubMatrix(obj=obj, selectCol=selectCol, submat_nnz=tsize, &
                   submat=submat, subIndices=subIndices)
END PROCEDURE obj_GetSubMatrix_1

!----------------------------------------------------------------------------
!                                                             FillSubMatrix
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Fill the submatrix of the selected columns
!
! Builds `submat` from the entries of `obj` in the columns where
! `selectCol` is true. `submat_nnz` is the number of these entries, from
! GetSubMatrixNNZ. GetSubMatrix1 and GetSubMatrix_1 share this code, so
! GetSubMatrix1 counts the entries once (easifem/base#1019).

SUBROUTINE FillSubMatrix(obj, selectCol, submat_nnz, submat, subIndices)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  LOGICAL(LGT), INTENT(IN) :: selectCol(:)
  !! true for the selected columns, size at least ncol of obj
  INTEGER(I4B), INTENT(IN) :: submat_nnz
  !! number of entries of the submatrix
  TYPE(CSRMatrix_), INTENT(INOUT) :: submat
  !! submatrix
  INTEGER(I4B), INTENT(INOUT) :: subIndices(:)
  !! positions in obj of the entries of submat; entries 1 to submat_nnz
  !! are set

#ifdef DEBUG_VER
  CHARACTER(*), PARAMETER :: myName = "FillSubMatrix()"
#endif

  INTEGER(I4B) :: nrow, ncol, inz, ii, irow, colIndx(2), icol, jj
  REAL(DFP) :: aval

  nrow = CSRMatrix_Size(obj, 1)
  ncol = CSRMatrix_Size(obj, 2)

#ifdef DEBUG_VER
  CALL AssertError1( &
    SIZE(subIndices) .GE. submat_nnz, myName, modName, __LINE__, &
    "SIZE(subIndices) = "//ToString(SIZE(subIndices))// &
    " is less than the number of entries of submat = "// &
    ToString(submat_nnz))
#endif

  ! The submatrix keeps the matrix property of obj only if every column
  ! is selected; dropping some columns breaks any symmetry.
  IF (ALL(selectCol(1:ncol))) THEN
    CALL CSRMatrix_Initiate(obj=submat, ncol=ncol, nrow=nrow, &
                            nnz=submat_nnz, matrixProp=obj%matrixProp)
  ELSE
    CALL CSRMatrix_Initiate(obj=submat, ncol=ncol, nrow=nrow, &
                            nnz=submat_nnz, matrixProp="UNSYM")
  END IF

  ! inz is the position of the first entry of the current row
  inz = 1
  CALL CSRMatrix_SetIA(obj=submat, irow=1, VALUE=inz)

  DO irow = 1, nrow
    colIndx = CSRMatrix_GetColIndex(obj=obj, irow=irow)

    jj = 0
    DO ii = colIndx(1), colIndx(2)
      icol = CSR_GetColNumber(obj%csr, ii)

      IF (selectCol(icol)) THEN
        CALL CSRMatrix_SetJA(obj=submat, indx=inz + jj, VALUE=icol)

        aval = CSRMatrix_GetSingleValue(obj=obj, indx=ii)

        CALL CSRMatrix_SetSingleValue(obj=submat, indx=inz + jj, &
                                      VALUE=aval)

        subIndices(inz + jj) = ii

        jj = jj + 1
      END IF
    END DO

    inz = inz + jj
    CALL CSRMatrix_SetIA(obj=submat, irow=irow + 1, VALUE=inz)
  END DO

  ! The pattern is complete: lock it. Rows keep the order of obj.
  ! idiag is not filled, so the diagonal is searched on demand.
  submat%csr%isSparsityLock = .TRUE.
  submat%csr%isSorted = obj%csr%isSorted
  submat%csr%isDiagStored = .FALSE.
END SUBROUTINE FillSubMatrix

!----------------------------------------------------------------------------
!                                                             GetSubMatrix1
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSubMatrix2
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_GetSubMatrix2()"
LOGICAL(LGT) :: isok
#endif
INTEGER(I4B) :: tsize

#ifdef DEBUG_VER
isok = ALLOCATED(submat%A)
CALL AssertError1( &
  isok, myName, modName, __LINE__, "submat%A is not allocated")
#endif

#ifdef DEBUG_VER
isok = SIZE(submat%A) .EQ. SIZE(subIndices)
CALL AssertError1(isok, myName, modName, __LINE__, &
                  "Size of submat%A not same as size of subIndices.")
#endif

CALL CSRMatrix_GetValue(obj=obj, indx=subIndices, ans=submat%A, tsize=tsize)
END PROCEDURE obj_GetSubMatrix2

!----------------------------------------------------------------------------
!                                                             Include Error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
