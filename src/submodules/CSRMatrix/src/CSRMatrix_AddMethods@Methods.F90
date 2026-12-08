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

!> author: Vikas Sharma, Ph. D.
! date:         22 March 2021
! summary: It contains method for setting values in [[CSRMatrix_]]

SUBMODULE(CSRMatrix_AddMethods) Methods
USE CSRMatrix_Method, ONLY: CSRMatrix_GetColIndex => GetColIndex
USE CSRMatrix_Method, ONLY: CSRMatrix_GetNNZ => GetNNZ
USE CSRMatrix_Method, ONLY: CSRMatrix_Size => Size
USE CSRMatrix_Method, ONLY: CSRMatrixAPLSB
USE CSRMatrix_Method, ONLY: CSRMatrixAPLSBSorted
USE CSRMatrix_Method, ONLY: OPERATOR(.StorageFMT.)
USE CSRSparsity_Method, ONLY: CSR_GetNNZ => GetNNZ
USE CSRSparsity_Method, ONLY: CSR_SetIA => SetIA
USE CSRSparsity_Method, ONLY: CSR_SetJA => SetJA
USE DOF_Method, ONLY: GetIndex
USE DOF_Method, ONLY: GetIndex_
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: GetNodeLoc_
USE DOF_Method, ONLY: OPERATOR(.tdof.)
USE ErrorHandling, ONLY: ErrorMsg
USE F95_BLAS, ONLY: Copy
USE F95_BLAS, ONLY: Scal
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: FMT_NODES
USE GlobalData, ONLY: stderr
USE InputUtility, ONLY: Input
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = __FILE__
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                            AddContribution
!----------------------------------------------------------------------------

MODULE PROCEDURE AddMaster1
! Internal variables
INTEGER(I4B) :: ii, jj, kk, trow, tcol

trow = SIZE(row)
tcol = SIZE(col)

DO ii = 1, trow
  DO kk = 1, tcol
    DO jj = obj%csr%IA(row(ii)), obj%csr%IA(row(ii) + 1) - 1
      IF (obj%csr%JA(jj) .EQ. col(kk)) THEN
        obj%A(jj) = obj%A(jj) + scale * VALUE(ii, kk)
        EXIT
      END IF
    END DO
  END DO
END DO

END PROCEDURE AddMaster1

!----------------------------------------------------------------------------
!                                                                 AddMaster
!----------------------------------------------------------------------------

MODULE PROCEDURE AddMaster2
! Internal variables
INTEGER(I4B) :: ii, jj, kk, trow, tcol

trow = SIZE(row)
tcol = SIZE(col)

DO ii = 1, trow
  DO kk = 1, tcol
    DO jj = obj%csr%IA(row(ii)), obj%csr%IA(row(ii) + 1) - 1
      IF (obj%csr%JA(jj) .EQ. col(kk)) THEN
        obj%A(jj) = obj%A(jj) + scale * VALUE
        EXIT
      END IF
    END DO
  END DO
END DO

END PROCEDURE AddMaster2

!----------------------------------------------------------------------------
!                                                            AddContribution
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add0
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

row = GetIndex(obj=obj%csr%idof, nodeNum=nodenum)
col = GetIndex(obj=obj%csr%jdof, nodeNum=nodenum)

CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)

IF (ALLOCATED(row)) DEALLOCATE (row)
IF (ALLOCATED(col)) DEALLOCATE (col)
END PROCEDURE obj_Add0

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_0
CALL GetIndex_(obj=obj%csr%idof, nodeNum=nodenum, ans=row, tsize=nrow)
CALL GetIndex_(obj=obj%csr%jdof, nodeNum=nodenum, ans=col, tsize=ncol)
CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_0

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add1
REAL(DFP), ALLOCATABLE :: m2(:, :)
INTEGER(I4B) :: m2_nrow, m2_ncol
LOGICAL(LGT) :: isSameFMT

! Unknown storage format: obj does not change
IF (storageFMT .NE. FMT_NODES .AND. storageFMT .NE. FMT_DOF) THEN
#ifdef DEBUG_VER
  ERROR STOP "CSRMatrix_AddMethods@Methods.F90:obj_Add1: "// &
    "storageFMT should be FMT_NODES or FMT_DOF"
#endif
  RETURN
END IF

isSameFMT = (storageFMT .EQ. (obj.StorageFMT.1)) .AND. &
            (storageFMT .EQ. (obj.StorageFMT.2))

IF (isSameFMT) THEN
  CALL Add(obj=obj, nodenum=nodenum, VALUE=VALUE, scale=scale)
  RETURN
END IF

! Rows follow idof and columns follow jdof
m2_nrow = SIZE(nodenum) * (.tdof.obj%csr%idof)
m2_ncol = SIZE(nodenum) * (.tdof.obj%csr%jdof)
ALLOCATE (m2(m2_nrow, m2_ncol))
CALL ConvertRowCol(obj=obj, nns=SIZE(nodenum), storageFMT=storageFMT, &
                   from=VALUE, to=m2)
CALL Add(obj=obj, nodenum=nodenum, VALUE=m2(1:m2_nrow, 1:m2_ncol), &
         scale=scale)
DEALLOCATE (m2)

END PROCEDURE obj_Add1

!----------------------------------------------------------------------------
!                                                                        Add_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_1
LOGICAL(LGT) :: isSameFMT

! Unknown storage format: obj does not change
IF (storageFMT .NE. FMT_NODES .AND. storageFMT .NE. FMT_DOF) THEN
#ifdef DEBUG_VER
  ERROR STOP "CSRMatrix_AddMethods@Methods.F90:obj_Add_1: "// &
    "storageFMT should be FMT_NODES or FMT_DOF"
#endif
  m2_nrow = 0
  m2_ncol = 0
  nrow = 0
  ncol = 0
  RETURN
END IF

isSameFMT = (storageFMT .EQ. (obj.StorageFMT.1)) .AND. &
            (storageFMT .EQ. (obj.StorageFMT.2))

IF (isSameFMT) THEN
  m2_nrow = 0
  m2_ncol = 0
  CALL Add_(obj=obj, nodenum=nodenum, VALUE=VALUE, scale=scale, &
            row=row, col=col, nrow=nrow, ncol=ncol)
  RETURN
END IF

! Rows follow idof and columns follow jdof
m2_nrow = SIZE(nodenum) * (.tdof.obj%csr%idof)
m2_ncol = SIZE(nodenum) * (.tdof.obj%csr%jdof)
CALL ConvertRowCol(obj=obj, nns=SIZE(nodenum), storageFMT=storageFMT, &
                   from=VALUE, to=m2)

CALL Add_(obj=obj, nodenum=nodenum, VALUE=m2(1:m2_nrow, 1:m2_ncol), &
          scale=scale, row=row, col=col, nrow=nrow, ncol=ncol)
END PROCEDURE obj_Add_1

!----------------------------------------------------------------------------
!                                                             ConvertRowCol
!----------------------------------------------------------------------------

! Converts an element matrix from storageFMT to the storage format of
! obj. Rows use tdof and storage format of idof, columns those of jdof.
! to(ii, jj) = from(rowMap(ii), colMap(jj)) for ii <= nrow, jj <= ncol,
! where nrow = nns * (.tdof. idof) and ncol = nns * (.tdof. jdof).
PURE SUBROUTINE ConvertRowCol(obj, nns, storageFMT, from, to)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! matrix that gives the DOF data
  INTEGER(I4B), INTENT(IN) :: nns
  !! number of nodes
  INTEGER(I4B), INTENT(IN) :: storageFMT
  !! storage format of from, FMT_NODES or FMT_DOF
  REAL(DFP), INTENT(IN) :: from(:, :)
  !! element matrix in storageFMT
  REAL(DFP), INTENT(INOUT) :: to(:, :)
  !! element matrix in the format of obj, to(1:nrow, 1:ncol)

  INTEGER(I4B), ALLOCATABLE :: rowMap(:), colMap(:)
  INTEGER(I4B) :: ii, jj, nrow, ncol

  nrow = nns * (.tdof.obj%csr%idof)
  ncol = nns * (.tdof.obj%csr%jdof)
  ALLOCATE (rowMap(nrow), colMap(ncol))

  CALL GetLocalMap(nns=nns, tdof=(.tdof.obj%csr%idof), &
                   fromFMT=storageFMT, toFMT=(obj.StorageFMT.1), ans=rowMap)
  CALL GetLocalMap(nns=nns, tdof=(.tdof.obj%csr%jdof), &
                   fromFMT=storageFMT, toFMT=(obj.StorageFMT.2), ans=colMap)

  DO jj = 1, ncol
    DO ii = 1, nrow
      to(ii, jj) = from(rowMap(ii), colMap(jj))
    END DO
  END DO

  DEALLOCATE (rowMap, colMap)
END SUBROUTINE ConvertRowCol

!----------------------------------------------------------------------------
!                                                               GetLocalMap
!----------------------------------------------------------------------------

! Local index in fromFMT of each local index in toFMT.
! FMT_NODES: index (inode - 1) * tdof + idof.
! FMT_DOF: index (idof - 1) * nns + inode.
PURE SUBROUTINE GetLocalMap(nns, tdof, fromFMT, toFMT, ans)
  INTEGER(I4B), INTENT(IN) :: nns
  !! number of nodes
  INTEGER(I4B), INTENT(IN) :: tdof
  !! number of degrees of freedom of each node
  INTEGER(I4B), INTENT(IN) :: fromFMT
  !! storage format of the input
  INTEGER(I4B), INTENT(IN) :: toFMT
  !! storage format of the output
  INTEGER(I4B), INTENT(INOUT) :: ans(:)
  !! map, size nns * tdof

  INTEGER(I4B) :: inode, idof, nodeIndx, dofIndx

  DO inode = 1, nns
    DO idof = 1, tdof
      nodeIndx = (inode - 1) * tdof + idof
      dofIndx = (idof - 1) * nns + inode
      IF (fromFMT .EQ. toFMT) THEN
        ans(nodeIndx) = nodeIndx
      ELSE IF (toFMT .EQ. FMT_NODES) THEN
        ans(nodeIndx) = dofIndx
      ELSE
        ans(dofIndx) = nodeIndx
      END IF
    END DO
  END DO
END SUBROUTINE GetLocalMap

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add2
obj%A = obj%A + scale * VALUE
END PROCEDURE obj_Add2

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add3
INTEGER(I4B) :: j

DO j = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
  IF (obj%csr%JA(j) .EQ. icolumn) THEN
    obj%A(j) = obj%A(j) + scale * VALUE
    EXIT
  END IF
END DO
END PROCEDURE obj_Add3

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add4
INTEGER(I4B) :: irow, icolumn

irow = GetNodeLoc(obj=obj%csr%idof, nodenum=inodenum, idof=idof)
icolumn = GetNodeLoc(obj=obj%csr%jdof, nodenum=jnodenum, idof=jdof)
CALL Add_(obj=obj, irow=irow, icolumn=icolumn, VALUE=VALUE, scale=scale)
END PROCEDURE obj_Add4

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add5
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

! the scalar goes to AddMaster2, no dense matrix is needed
row = GetIndex(obj=obj%csr%idof, nodeNum=nodenum)
col = GetIndex(obj=obj%csr%jdof, nodeNum=nodenum)
CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)

DEALLOCATE (row, col)
END PROCEDURE obj_Add5

!----------------------------------------------------------------------------
!                                                                        Add_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_5
CALL GetIndex_(obj=obj%csr%idof, nodeNum=nodenum, ans=row, tsize=nrow)
CALL GetIndex_(obj=obj%csr%jdof, nodeNum=nodenum, ans=col, tsize=ncol)
CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_5

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add6
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

row = GetIndex(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar)
col = GetIndex(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar)

CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)

DEALLOCATE (row, col)
END PROCEDURE obj_Add6

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_6
CALL GetIndex_(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, ans=row, &
               tsize=nrow)
CALL GetIndex_(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, ans=col, &
               tsize=ncol)
CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_6

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add7
INTEGER(I4B) :: irow, icolumn

irow = GetNodeLoc(obj=obj%csr%idof, nodenum=iNodeNum, ivar=ivar, &
                  idof=idof)
icolumn = GetNodeLoc(obj=obj%csr%jdof, nodenum=jNodeNum, ivar=jvar, &
                     idof=jdof)

CALL Add_(obj=obj, irow=irow, icolumn=icolumn, VALUE=VALUE, scale=scale)
END PROCEDURE obj_Add7

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add8
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

row = GetIndex(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, idof=idof)
col = GetIndex(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, idof=jdof)

CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)

DEALLOCATE (row, col)
END PROCEDURE obj_Add8

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_8
CALL GetIndex_(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, idof=idof, &
               ans=row, tsize=nrow)
CALL GetIndex_(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, idof=jdof, &
               ans=col, tsize=ncol)
CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_8

!----------------------------------------------------------------------------
!                                                                        Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add9
INTEGER(I4B) :: irow, icolumn

irow = GetNodeLoc(obj=obj%csr%idof, nodenum=iNodeNum, ivar=ivar, &
                  spacecompo=ispacecompo, timecompo=itimecompo)
icolumn = GetNodeLoc(obj=obj%csr%jdof, nodenum=jNodeNum, ivar=jvar, &
                     spacecompo=jspacecompo, timecompo=jtimecompo)
CALL Add_(obj=obj, irow=irow, icolumn=icolumn, VALUE=VALUE, scale=scale)
END PROCEDURE obj_Add9

!----------------------------------------------------------------------------
!                                                                     Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add10
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)
!
row = GetIndex(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar)
col = GetIndex(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar)
CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)

DEALLOCATE (row, col)
END PROCEDURE obj_Add10

!----------------------------------------------------------------------------
!                                                                        Add_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_10
CALL GetIndex_(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, &
               ans=row, tsize=nrow)
CALL GetIndex_(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, &
               ans=col, tsize=ncol)

CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), &
               VALUE=VALUE, scale=scale)
END PROCEDURE obj_Add_10

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add11
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

row = GetNodeLoc(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, idof=idof)
col = GetNodeLoc(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, idof=jdof)
CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)

DEALLOCATE (row, col)
END PROCEDURE obj_Add11

!----------------------------------------------------------------------------
!                                                                       Add_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_11
CALL GetNodeLoc_(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, idof=idof, &
                 ans=row, tsize=nrow)
CALL GetNodeLoc_(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, idof=jdof, &
                 ans=col, tsize=ncol)
CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_11

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add12
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

row = GetNodeLoc(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, &
                 spacecompo=ispacecompo, timecompo=itimecompo)

col = GetNodeLoc(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, &
                 spacecompo=jspacecompo, timecompo=jtimecompo)

CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)

DEALLOCATE (row, col)
END PROCEDURE obj_Add12

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_12
CALL GetNodeLoc_(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, &
                 spacecompo=ispacecompo, timecompo=itimecompo, &
                 ans=row, tsize=nrow)

CALL GetNodeLoc_(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, &
                 spacecompo=jspacecompo, timecompo=jtimecompo, &
                 ans=col, tsize=ncol)

CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_12

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add13
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

row = GetNodeLoc(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, &
                 spacecompo=ispacecompo, timecompo=itimecompo)

col = GetNodeLoc(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, &
                 spacecompo=jspacecompo, timecompo=jtimecompo)

CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)
DEALLOCATE (row, col)
END PROCEDURE obj_Add13

!----------------------------------------------------------------------------
!                                                                       Add_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_13
CALL GetNodeLoc_(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, &
                 spacecompo=ispacecompo, timecompo=itimecompo, &
                 ans=row, tsize=nrow)

CALL GetNodeLoc_(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, &
                 spacecompo=jspacecompo, timecompo=jtimecompo, &
                 ans=col, tsize=ncol)
CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_13

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add14
! Internal variables
INTEGER(I4B), ALLOCATABLE :: row(:), col(:)

row = GetNodeLoc(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, &
                 spacecompo=ispacecompo, timecompo=itimecompo)

col = GetNodeLoc(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, &
                 spacecompo=jspacecompo, timecompo=jtimecompo)

CALL AddMaster(obj=obj, row=row, col=col, VALUE=VALUE, scale=scale)
DEALLOCATE (row, col)
END PROCEDURE obj_Add14

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add_14
CALL GetNodeLoc_(obj=obj%csr%idof, nodeNum=iNodeNum, ivar=ivar, &
                 spacecompo=ispacecompo, timecompo=itimecompo, &
                 ans=row, tsize=nrow)

CALL GetNodeLoc_(obj=obj%csr%jdof, nodeNum=jNodeNum, ivar=jvar, &
                 spacecompo=jspacecompo, timecompo=jtimecompo, &
                 ans=col, tsize=ncol)

CALL AddMaster(obj=obj, row=row(1:nrow), col=col(1:ncol), VALUE=VALUE, &
               scale=scale)
END PROCEDURE obj_Add_14

!----------------------------------------------------------------------------
!                                                                       Add
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Add15
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_Add15()"
LOGICAL(LGT) :: isok
#endif

LOGICAL(LGT) :: sameStructure0, isSorted0
INTEGER(I4B) :: nrow, ncol, nzmax, ierr
REAL(DFP), ALLOCATABLE :: tA(:)
INTEGER(I4B), ALLOCATABLE :: tIA(:), tJA(:)

sameStructure0 = Input(default=.FALSE., option=isSameStructure)

IF (sameStructure0) THEN
  obj%A = obj%A + scale * VALUE%A
  RETURN
END IF

isSorted0 = Input(default=.FALSE., option=isSorted)

nrow = CSRMatrix_SIZE(obj, 1)
ncol = CSRMatrix_SIZE(obj, 2)

#ifdef DEBUG_VER
isok = (CSRMatrix_SIZE(VALUE, 1) .EQ. nrow) .AND. &
       (CSRMatrix_SIZE(VALUE, 2) .EQ. ncol)
IF (.NOT. isok) THEN
  CALL ErrorMsg(msg="obj and VALUE do not have the same shape", &
                file=modName, routine=myName, line=__LINE__, &
                unitno=stderr)
  RETURN
END IF
#endif

! number of entries in the union of the two patterns
nzmax = CSR_GetNNZ(obj1=obj%csr, obj2=VALUE%csr, op="+", &
                   isSorted=isSorted0)

! The result goes to new arrays: the input and output arrays of
! CSRMatrixAPLSB must not be the same.
ALLOCATE (tA(nzmax), tJA(nzmax), tIA(nrow + 1))

IF (isSorted0) THEN
  CALL CSRMatrixAPLSBSorted( &
    nrow=nrow, ncol=ncol, a=obj%A, ja=obj%csr%ja, ia=obj%csr%ia, &
    s=scale, b=VALUE%a, jb=VALUE%csr%ja, ib=VALUE%csr%ia, c=tA, &
    jc=tJA, ic=tIA, nzmax=nzmax, ierr=ierr)

ELSE
  CALL CSRMatrixAPLSB( &
    nrow=nrow, ncol=ncol, a=obj%A, ja=obj%csr%ja, ia=obj%csr%ia, &
    s=scale, b=VALUE%a, jb=VALUE%csr%ja, ib=VALUE%csr%ia, &
    c=tA, jc=tJA, ic=tIA, nzmax=nzmax, ierr=ierr)
END IF

#ifdef DEBUG_VER
isok = ierr .EQ. 0
IF (.NOT. isok) THEN
  CALL ErrorMsg(msg="CSRMatrixAPLSB failed; obj is not changed", &
                file=modName, routine=myName, line=__LINE__, &
                unitno=stderr)
  RETURN
END IF
#endif

! If VALUE adds new entries, the positions of the entries change.
! The stored diagonal positions are then out of date. The unsorted
! algorithm puts the new entries at the end of each row.
IF (nzmax .NE. obj%csr%nnz) THEN
  obj%csr%nnz = nzmax
  obj%csr%isSorted = isSorted0
  obj%csr%isDiagStored = .FALSE.
  IF (ALLOCATED(obj%csr%idiag)) DEALLOCATE (obj%csr%idiag)
END IF

CALL MOVE_ALLOC(from=tA, to=obj%A)
CALL MOVE_ALLOC(from=tJA, to=obj%csr%JA)
CALL MOVE_ALLOC(from=tIA, to=obj%csr%IA)
END PROCEDURE obj_Add15

!----------------------------------------------------------------------------
!                                                               AddToSTMatrix
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_AddToSTMatrix1
REAL(DFP) :: scale0
INTEGER(I4B) :: icol
INTEGER(I4B) :: irow_rhs, trow_rhs, icol_rhs, colIndex_rhs(2), &
                tcol_rhs
INTEGER(I4B) :: irow_lhs, icol_lhs, colIndex_lhs(2), &
                offAdd_row_lhs, offAdd_col_lhs

scale0 = Input(default=1.0_DFP, option=scale)

trow_rhs = CSRMatrix_Size(obj=VALUE, dims=1)
offAdd_row_lhs = (itimecompo - 1) * trow_rhs

! start row loop
DO irow_rhs = 1, trow_rhs
  ! Get the starting and ending data index for irow in value
  colIndex_rhs = CSRMatrix_GetColIndex(obj=VALUE, irow=irow_rhs)
  tcol_rhs = colIndex_rhs(2) - colIndex_rhs(1) + 1

  ! Calculate the column offAdd for lhs
  offAdd_col_lhs = (jtimecompo - 1) * tcol_rhs

  irow_lhs = offAdd_row_lhs + irow_rhs
  colIndex_lhs = CSRMatrix_GetColIndex(obj=obj, irow=irow_lhs)

  DO icol = 1, tcol_rhs
    icol_rhs = colIndex_rhs(1) + icol - 1
    icol_lhs = colIndex_lhs(1) + offAdd_col_lhs + icol - 1

    obj%A(icol_lhs) = obj%A(icol_lhs) + scale0 * VALUE%A(icol_rhs)
  END DO
END DO
END PROCEDURE obj_AddToSTMatrix1

!----------------------------------------------------------------------------
!                                                             Include Errror
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE Methods
