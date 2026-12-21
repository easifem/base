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

!! authors: Vikas Sharma, Ph. D.
! date: 14 July 2021
! summary: This submodule contains the methods for sparse matrix

SUBMODULE(CSRMatrix_GetMethods) Methods
USE CSRMatrix_GetMethods
USE CSRMatrix_SetMethods
USE CSRSparsity_Method
USE DOF_GetMethods
USE ErrorHandling
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: stderr
USE InputUtility
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = "CSRMatrix_GetMethods@Methods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                     GetIA
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetIA
ans = GetIA(obj%csr, irow)
END PROCEDURE obj_GetIA

!----------------------------------------------------------------------------
!                                                                     GetJA
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetJA
ans = GetJA(obj%csr, indx)
END PROCEDURE obj_GetJA

!----------------------------------------------------------------------------
!                                                           GetSingleValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSingleValue
ans = obj%A(indx)
END PROCEDURE obj_GetSingleValue

!----------------------------------------------------------------------------
!                                                           GetSeveralValues
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetSeveralValue
INTEGER(I4B) :: ii, tsize
tsize = SIZE(indx)
DO ii = 1, tsize; ans(ii) = obj%A(indx(ii)); END DO
END PROCEDURE obj_GetSeveralValue

!----------------------------------------------------------------------------
!                                                             GetStorageFMT
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetStorageFMT
IF (i .EQ. 1) THEN
  ans = obj%csr%idof%storageFMT
ELSE
  ans = obj%csr%jdof%storageFMT
END IF
END PROCEDURE obj_GetStorageFMT

!----------------------------------------------------------------------------
!                                                            GetMatrixProp
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMatrixProp
ans = TRIM(obj%matrixProp)
END PROCEDURE obj_GetMatrixProp

!----------------------------------------------------------------------------
!                                                              GetDOFPointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetDOFPointer
IF (i .EQ. 1) THEN
  ans => obj%csr%idof
ELSE
  ans => obj%csr%jdof
END IF
END PROCEDURE obj_GetDOFPointer

!----------------------------------------------------------------------------
!                                                                 isSquare
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_isSquare
IF (obj%csr%nrow .EQ. obj%csr%ncol) THEN
  ans = .TRUE.
ELSE
  ans = .FALSE.
END IF
END PROCEDURE obj_isSquare

!----------------------------------------------------------------------------
!                                                               isRectangle
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_isRectangle
IF (obj%csr%nrow .EQ. obj%csr%ncol) THEN
  ans = .FALSE.
ELSE
  ans = .TRUE.
END IF
END PROCEDURE obj_isRectangle

!----------------------------------------------------------------------------
!                                                               GetColNumber
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColNumber
ans = GetColNumber(obj%csr, indx)
END PROCEDURE obj_GetColNumber

!----------------------------------------------------------------------------
!                                                               GetColIndex
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetColIndex
ans = GetColIndex(obj%csr, irow)
END PROCEDURE obj_GetColIndex

!----------------------------------------------------------------------------
!                                                              startColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_startColumn
ans = obj%csr.startColumn.irow
END PROCEDURE obj_startColumn

!----------------------------------------------------------------------------
!                                                              endColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_endColumn
ans = obj%csr.endColumn.irow
END PROCEDURE obj_endColumn

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get0
! Internal variables
INTEGER(I4B), ALLOCATABLE :: indx(:)
INTEGER(I4B) :: ii, jj

nrow = .tdof. (obj%csr%idof)
nrow = nrow * SIZE(nodenum)

ncol = .tdof. (obj%csr%jdof)
ncol = ncol * SIZE(nodenum)

ALLOCATE (indx(nrow + ncol))

CALL GetIndex_(obj=obj%csr%idof, nodeNum=nodenum, &
               ans=indx(1:), tsize=ii)

CALL GetIndex_(obj=obj%csr%jdof, nodeNum=nodenum, &
               ans=indx(nrow + 1:), tsize=ii)

! row = GetIndex(obj=obj%csr%idof, nodeNum=nodenum)
! col = GetIndex(obj=obj%csr%jdof, nodeNum=nodenum)

VALUE(1:nrow, 1:ncol) = 0.0_DFP

DO ii = 1, nrow
  DO jj = 1, ncol
    CALL GetValue(obj=obj, VALUE=VALUE(ii, jj), irow=indx(ii), &
                  icolumn=indx(nrow + jj))
  END DO
END DO

DEALLOCATE (indx)

END PROCEDURE obj_Get0

!----------------------------------------------------------------------------
!                                                                 GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get1
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)
INTEGER(I4B) :: nns, tdofRow, tdofCol, aa, kk, ii, jj

nns = SIZE(nodenum)
tdofRow = .tdof. (obj%csr%idof)
tdofCol = .tdof. (obj%csr%jdof)
nrow = tdofRow * nns
ncol = tdofCol * nns

ALLOCATE (row(nrow), col(ncol))

! The position of (node aa, dof kk) in VALUE follows storageFMT.
! The global row (column) number follows the row (column) DOF of obj.
DO kk = 1, tdofRow
  DO aa = 1, nns
    ii = LocalIndex(aa, kk, tdofRow)
    row(ii) = GetNodeLoc(obj=obj%csr%idof, nodenum=nodenum(aa), idof=kk)
  END DO
END DO

DO kk = 1, tdofCol
  DO aa = 1, nns
    jj = LocalIndex(aa, kk, tdofCol)
    col(jj) = GetNodeLoc(obj=obj%csr%jdof, nodenum=nodenum(aa), idof=kk)
  END DO
END DO

CALL GetValue(obj=obj, irow=row, icolumn=col, VALUE=VALUE, nrow=ii, &
              ncol=jj)

DEALLOCATE (row, col)

CONTAINS

! Position of (node inode, dof idof) in a list of nns nodes with tdof
! dofs per node
PURE FUNCTION LocalIndex(inode, idof, tdof) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: inode
  INTEGER(I4B), INTENT(IN) :: idof
  INTEGER(I4B), INTENT(IN) :: tdof
  INTEGER(I4B) :: ans

  IF (storageFMT .EQ. FMT_NODES) THEN
    ans = (inode - 1) * tdof + idof
  ELSE
    ans = (idof - 1) * nns + inode
  END IF
END FUNCTION LocalIndex

END PROCEDURE obj_Get1

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get2
INTEGER(I4B) :: j

VALUE = 0.0_DFP
DO j = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
  IF (obj%csr%JA(j) .EQ. icolumn) THEN
    VALUE = obj%A(j)
    EXIT
  END IF
END DO

END PROCEDURE obj_Get2

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get3
INTEGER(I4B) :: irow, icolumn
irow = GetNodeLoc(obj=obj%csr%idof, nodenum=iNodeNum, idof=iDOF)
icolumn = GetNodeLoc(obj=obj%csr%jdof, nodenum=jNodeNum, idof=jDOF)
CALL GetValue(obj=obj, irow=irow, icolumn=icolumn, VALUE=VALUE)
END PROCEDURE obj_Get3

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get4
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)
INTEGER(I4B) :: ii, jj

row = GetIndex(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar)
col = GetIndex(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar)

nrow = SIZE(row)
ncol = SIZE(col)

DO ii = 1, nrow
  DO jj = 1, ncol
    CALL GetValue(obj=obj, VALUE=VALUE(ii, jj), irow=row(ii), &
                  icolumn=col(jj))
  END DO
END DO

IF (ALLOCATED(row)) DEALLOCATE (row)
IF (ALLOCATED(col)) DEALLOCATE (col)
END PROCEDURE obj_Get4

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get5
INTEGER(I4B) :: irow, icolumn
irow = GetNodeLoc(obj=obj%csr%idof, nodenum=iNodeNum, ivar=ivar, idof=iDOF)
icolumn = GetNodeLoc(obj=obj%csr%jdof, nodenum=jNodeNum, ivar=jvar, idof=jDOF)
CALL GetValue(obj=obj, irow=irow, icolumn=icolumn, VALUE=VALUE)
END PROCEDURE obj_Get5

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get6
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)
INTEGER(I4B) :: ii, jj

row = GetIndex(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, idof=idof)
col = GetIndex(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, idof=jdof)

nrow = SIZE(row)
ncol = SIZE(col)

DO ii = 1, nrow
  DO jj = 1, ncol
    CALL GetValue(obj=obj, VALUE=VALUE(ii, jj), irow=row(ii), &
                  icolumn=col(jj))
  END DO
END DO

IF (ALLOCATED(row)) DEALLOCATE (row)
IF (ALLOCATED(col)) DEALLOCATE (col)
END PROCEDURE obj_Get6

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get7
INTEGER(I4B) :: irow, icolumn

irow = GetNodeLoc(obj=obj%csr%idof, nodenum=iNodeNum, ivar=ivar, &
                  spacecompo=ispacecompo, timecompo=itimecompo)
icolumn = GetNodeLoc(obj=obj%csr%jdof, nodenum=jNodeNum, ivar=jvar, &
                     spacecompo=jspacecompo, timecompo=jtimecompo)
CALL GetValue(obj=obj, irow=irow, icolumn=icolumn, VALUE=VALUE)
END PROCEDURE obj_Get7

!----------------------------------------------------------------------------
!                                                             GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get8
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Get8()"
#endif
INTEGER(I4B) :: myindx(6, 2), idof1, jdof1, idof2, jdof2, &
                row1, row2, col1, col2
LOGICAL(LGT) :: isok

! 1 ivar
! 2 ispacecompo
! 3 itimecompo
! 4 jvar
! 5 jspacecompo
! 6 jtimecompo

isok = PRESENT(ierr)
IF (isok) ierr = 0

myindx(1, 1) = Input(default=1, option=ivar1)
myindx(2, 1) = Input(default=1, option=ispacecompo1)
myindx(3, 1) = Input(default=1, option=itimecompo1)
myindx(4, 1) = Input(default=1, option=jvar1)
myindx(5, 1) = Input(default=1, option=jspacecompo1)
myindx(6, 1) = Input(default=1, option=jtimecompo1)

myindx(1, 2) = Input(default=1, option=ivar2)
myindx(2, 2) = Input(default=1, option=ispacecompo2)
myindx(3, 2) = Input(default=1, option=itimecompo2)
myindx(4, 2) = Input(default=1, option=jvar2)
myindx(5, 2) = Input(default=1, option=jspacecompo2)
myindx(6, 2) = Input(default=1, option=jtimecompo2)

idof1 = GetIDOF(obj=obj1%csr%idof, ivar=myindx(1, 1), &
                spacecompo=myindx(2, 1), timecompo=myindx(3, 1))
row1 = obj1%csr%idof.tNodes.idof1

jdof1 = GetIDOF(obj=obj1%csr%jdof, ivar=myindx(4, 1), &
                spacecompo=myindx(5, 1), timecompo=myindx(6, 1))
col1 = obj1%csr%jdof.tNodes.jdof1

idof2 = GetIDOF(obj=obj2%csr%idof, ivar=myindx(1, 2), &
                spacecompo=myindx(2, 2), timecompo=myindx(3, 2))
row2 = obj2%csr%idof.tNodes.idof2

jdof2 = GetIDOF(obj=obj2%csr%jdof, ivar=myindx(4, 2), &
                spacecompo=myindx(5, 2), timecompo=myindx(6, 2))
col2 = obj2%csr%jdof.tNodes.jdof2

! a size mismatch would read or write outside the block; report it in
! ierr and return without copying (easifem/base#1019)
isok = (row1 .EQ. row2) .AND. (col1 .EQ. col2)
IF (.NOT. isok) THEN
  IF (PRESENT(ierr)) ierr = 1
#ifdef DEBUG_VER
  CALL ErrorMsg(msg="the blocks of obj1 and obj2 do not have the same "// &
                "number of nodes; obj2 is not changed", &
                file=modName, routine=myName, line=__LINE__, &
                unitno=stderr)
#endif
  RETURN
END IF

CALL CSR2CSR_Get_Master(obj1=obj1, obj2=obj2, idof1=idof1, idof2=idof2, &
                        jdof1=jdof1, jdof2=jdof2, tNodes1=row1, tNodes2=col1)
END PROCEDURE obj_Get8

!----------------------------------------------------------------------------
!                                                                   GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get9
INTEGER(I4B) :: irow(SIZE(iNodeNum)), icolumn(SIZE(jNodeNum))

irow = GetNodeLoc(obj=obj%csr%idof, nodenum=iNodeNum, ivar=ivar, &
                  spacecompo=ispacecompo, timecompo=itimecompo)

icolumn = GetNodeLoc(obj=obj%csr%jdof, nodenum=jNodeNum, ivar=jvar, &
                     spacecompo=jspacecompo, timecompo=jtimecompo)

CALL GetValue(obj=obj, irow=irow, icolumn=icolumn, VALUE=VALUE, &
              nrow=nrow, ncol=ncol)
END PROCEDURE obj_Get9

!----------------------------------------------------------------------------
!                                                               GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get10
INTEGER(I4B) :: ii, jj

nrow = SIZE(irow)
ncol = SIZE(icolumn)
DO jj = 1, ncol
  DO ii = 1, nrow
    CALL GetValue(obj=obj, VALUE=VALUE(ii, jj), irow=irow(ii), &
                  icolumn=icolumn(jj))
  END DO
END DO

END PROCEDURE obj_Get10

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get11
ans = obj%A(indx)
END PROCEDURE obj_Get11

!----------------------------------------------------------------------------
!                                                                    GetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Get12
INTEGER(I4B) :: ii
tsize = SIZE(indx)
DO ii = 1, tsize; ans(ii) = obj%A(indx(ii)); END DO
END PROCEDURE obj_Get12

!----------------------------------------------------------------------------
!                                                            CSR2CSRGetValue
!----------------------------------------------------------------------------

MODULE PROCEDURE CSR2CSR_Get_Master
INTEGER(I4B) :: ii, jj
REAL(DFP) :: VALUE
DO jj = 1, tNodes2
  DO ii = 1, tNodes1
    CALL GetValue(obj=obj1, idof=idof1, jdof=jdof1, iNodeNum=ii, &
                  jNodeNum=jj, VALUE=VALUE)

    CALL Set(obj=obj2, idof=idof2, jdof=jdof2, iNodeNum=ii, jNodeNum=jj, &
             VALUE=VALUE)
  END DO
END DO
END PROCEDURE CSR2CSR_Get_Master

!----------------------------------------------------------------------------
!                                                                GetBandwidth
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetBandwidth
INTEGER(I4B) :: irow, icol, ii

ml = 0
mu = 0
IF (obj%csr%IA(obj%csr%nrow + 1) .LE. 1) RETURN

! smaller than the bandwidths of any entry
ml = -obj%csr%ncol
mu = -obj%csr%nrow

DO irow = 1, obj%csr%nrow
  DO ii = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
    icol = obj%csr%JA(ii)
    ml = MAX(ml, irow - icol)
    mu = MAX(mu, icol - irow)
  END DO
END DO
END PROCEDURE obj_GetBandwidth

!----------------------------------------------------------------------------
!                                                                   GetMaxNNZ
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetMaxNNZ
INTEGER(I4B) :: ii, icol
INTEGER(I4B), ALLOCATABLE :: counts(:)

ans = 0

IF (dims .EQ. 1) THEN
  DO ii = 1, obj%csr%nrow
    ans = MAX(ans, obj%csr%IA(ii + 1) - obj%csr%IA(ii))
  END DO
  RETURN
END IF

ALLOCATE (counts(obj%csr%ncol))
counts = 0

DO ii = 1, obj%csr%IA(obj%csr%nrow + 1) - 1
  icol = obj%csr%JA(ii)
  counts(icol) = counts(icol) + 1
  ans = MAX(ans, counts(icol))
END DO
END PROCEDURE obj_GetMaxNNZ

!----------------------------------------------------------------------------
!                                                               Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
