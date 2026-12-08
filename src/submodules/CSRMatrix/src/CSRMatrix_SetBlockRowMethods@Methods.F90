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

SUBMODULE(CSRMatrix_SetBlockRowMethods) Methods
USE CSRMatrix_GetMethods, ONLY: OPERATOR(.StorageFMT.)
USE DOF_Method, ONLY: GetIndex
USE DOF_Method, ONLY: GetNodeLoc
USE DOF_Method, ONLY: OPERATOR(.DOFEndIndex.)
USE DOF_Method, ONLY: OPERATOR(.DOFStartIndex.)
USE DOF_Method, ONLY: OPERATOR(.tNames.)
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: FMT_DOF
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stderr
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                          IsSetBlockRowOK
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Debug checks of setBlockRow
!
! Checks the size of VALUE, both bounds of irow and jvar, and the
! storage format of the column DOF. Writes an error message on stderr
! and returns .FALSE. on the first failed check (easifem/base#1020).

#ifdef DEBUG_VER
FUNCTION IsSetBlockRowOK(obj, jvar, irow, tsize, routine) RESULT(isok)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  INTEGER(I4B), INTENT(IN) :: jvar
  !! physical variable of the column DOF
  INTEGER(I4B), INTENT(IN) :: irow
  !! row index
  INTEGER(I4B), INTENT(IN) :: tsize
  !! size of VALUE; pass ncol for a scalar VALUE
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT) :: isok
  !! true if all checks pass

  CHARACTER(:), ALLOCATABLE :: msg

  isok = .FALSE.
  IF (tsize .LT. obj%csr%ncol) THEN
    msg = "SIZE of VALUE should be at least the number of columns of "// &
          "the matrix"
  ELSE IF (irow .LT. 1 .OR. irow .GT. obj%csr%nrow) THEN
    msg = "irow is out of bound"
  ELSE IF (jvar .LT. 1 .OR. jvar .GT. (.tNames.obj%csr%jdof)) THEN
    msg = "jvar is out of bound"
  ELSE IF ((obj.StorageFMT.2) .NE. FMT_DOF) THEN
    msg = "storage format of the column DOF should be FMT_DOF"
  ELSE
    isok = .TRUE.
    RETURN
  END IF

  CALL ErrorMsg(msg=msg, file=__FILE__, routine=routine, line=__LINE__, &
                unitno=stderr)
END FUNCTION IsSetBlockRowOK
#endif

!----------------------------------------------------------------------------
!                                                              setBlockRow
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockRow1
INTEGER(I4B) :: jj, c(3), col_start, col_end

#ifdef DEBUG_VER
IF (.NOT. IsSetBlockRowOK(obj=obj, jvar=jvar, irow=irow, &
                          tsize=obj%csr%ncol, &
                          routine="csrMat_setBlockRow1()")) RETURN
#endif

ASSOCIATE (jdofobj => obj%csr%jdof)
!!
!! start, end, stride of idof
!!
c = getNodeLoc(obj=jdofobj, idof=(jdofobj.DOFStartIndex.jvar))
col_start = c(1) ! start
c = getNodeLoc(obj=jdofobj, idof=(jdofobj.DOFEndIndex.jvar))
col_end = c(2) ! end
!!
DO jj = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
  IF ((obj%csr%JA(jj) .GE. col_start) .AND. &
      (obj%csr%JA(jj) .LE. col_end)) THEN
    obj%A(jj) = value
  END IF
END DO
  !!
END ASSOCIATE
  !!
END PROCEDURE csrMat_setBlockRow1

!----------------------------------------------------------------------------
!                                                              setBlockRow
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockRow2
INTEGER(I4B) :: jj, c(3), col_start, col_end

#ifdef DEBUG_VER
IF (.NOT. IsSetBlockRowOK(obj=obj, jvar=jvar, irow=irow, &
                          tsize=SIZE(VALUE), &
                          routine="csrMat_setBlockRow2()")) RETURN
#endif

ASSOCIATE (jdofobj => obj%csr%jdof)
  !!
  !! start, end, stride of idof
  !!
c = getNodeLoc(obj=jdofobj, idof=(jdofobj.DOFStartIndex.jvar))
col_start = c(1) ! start
c = getNodeLoc(obj=jdofobj, idof=(jdofobj.DOFEndIndex.jvar))
col_end = c(2) ! end
  !!
DO jj = obj%csr%IA(irow), obj%csr%IA(irow + 1) - 1
  IF ((obj%csr%JA(jj) .GE. col_start) .AND. &
      (obj%csr%JA(jj) .LE. col_end)) THEN
    obj%A(jj) = value(obj%csr%JA(jj))
  END IF
END DO
!!
END ASSOCIATE
!!
END PROCEDURE csrMat_setBlockRow2

!----------------------------------------------------------------------------
!                                                               setBlockRow
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockRow3
CALL SetBlockRow( &
  & obj=obj, &
  & jvar=jvar, &
  & irow=getNodeLoc(obj=obj%csr%idof, nodeNum=nodenum, &
  & ivar=ivar, idof=idof), &
  & value=value)
END PROCEDURE csrMat_setBlockRow3

!----------------------------------------------------------------------------
!                                                               setBlockRow
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockRow4
CALL SetBlockRow( &
  & obj=obj, &
  & jvar=jvar, &
  & irow=getNodeLoc(obj=obj%csr%idof, nodeNum=nodenum, &
  & ivar=ivar, idof=idof), &
  & value=value)
END PROCEDURE csrMat_setBlockRow4

!----------------------------------------------------------------------------
!                                                               setBlockRow
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockRow5
CALL SetBlockRow( &
  & obj=obj, &
  & jvar=jvar, &
  & irow=getIndex( &
    & obj=obj%csr%idof, &
    & nodeNum=nodenum, &
    & ivar=ivar, &
    & spacecompo=spacecompo, &
    & timecompo=timecompo), &
  & value=value)
END PROCEDURE csrMat_setBlockRow5

!----------------------------------------------------------------------------
!                                                               setBlockRow
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockRow6
CALL SetBlockRow( &
  & obj=obj, &
  & jvar=jvar, &
  & irow=getIndex( &
    & obj=obj%csr%idof, &
    & nodeNum=nodenum, &
    & ivar=ivar, &
    & spacecompo=spacecompo, &
    & timecompo=timecompo), &
  & value=value)
END PROCEDURE csrMat_setBlockRow6

END SUBMODULE Methods
