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

SUBMODULE(CSRMatrix_SetBlockColMethods) Methods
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
!                                                          IsSetBlockColOK
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Debug checks of setBlockColumn
!
! Checks the size of VALUE, both bounds of icolumn and ivar, and the
! storage format of the row DOF. Writes an error message on stderr and
! returns .FALSE. on the first failed check (easifem/base#1020).

#ifdef DEBUG_VER
FUNCTION IsSetBlockColOK(obj, ivar, icolumn, tsize, routine) RESULT(isok)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  INTEGER(I4B), INTENT(IN) :: ivar
  !! physical variable of the row DOF
  INTEGER(I4B), INTENT(IN) :: icolumn
  !! column index
  INTEGER(I4B), INTENT(IN) :: tsize
  !! size of VALUE; pass nrow for a scalar VALUE
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT) :: isok
  !! true if all checks pass

  CHARACTER(:), ALLOCATABLE :: msg

  isok = .FALSE.
  IF (tsize .LT. obj%csr%nrow) THEN
    msg = "SIZE of VALUE should be at least the number of rows of the "// &
          "matrix"
  ELSE IF (icolumn .LT. 1 .OR. icolumn .GT. obj%csr%ncol) THEN
    msg = "icolumn is out of bound"
  ELSE IF (ivar .LT. 1 .OR. ivar .GT. (.tNames.obj%csr%idof)) THEN
    msg = "ivar is out of bound"
  ELSE IF ((obj.StorageFMT.1) .NE. FMT_DOF) THEN
    msg = "storage format of the row DOF should be FMT_DOF"
  ELSE
    isok = .TRUE.
    RETURN
  END IF

  CALL ErrorMsg(msg=msg, file=__FILE__, routine=routine, line=__LINE__, &
                unitno=stderr)
END FUNCTION IsSetBlockColOK
#endif

!----------------------------------------------------------------------------
!                                                              setBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockColumn1
INTEGER(I4B) :: ii, jj, c(3), row_start, row_end

#ifdef DEBUG_VER
IF (.NOT. IsSetBlockColOK(obj=obj, ivar=ivar, icolumn=icolumn, &
                          tsize=obj%csr%nrow, &
                          routine="csrMat_setBlockColumn1()")) RETURN
#endif

ASSOCIATE (idofobj => obj%csr%idof)
  !!
  !! start, end, stride of idof
  !!
c = getNodeLoc(obj=idofobj, idof=(idofobj.DOFStartIndex.ivar))
row_start = c(1) ! start
c = getNodeLoc(idofobj, (idofobj.DOFEndIndex.ivar))
row_end = c(2) ! end
  !!
DO ii = row_start, row_end
  DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
    IF (obj%csr%JA(jj) .EQ. icolumn) &
      & obj%A(jj) = value
  END DO
END DO
  !!
END ASSOCIATE
  !!
END PROCEDURE csrMat_setBlockColumn1

!----------------------------------------------------------------------------
!                                                              setBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockColumn2
INTEGER(I4B) :: ii, c(3), row_start, row_end, jj

#ifdef DEBUG_VER
IF (.NOT. IsSetBlockColOK(obj=obj, ivar=ivar, icolumn=icolumn, &
                          tsize=SIZE(VALUE), &
                          routine="csrMat_setBlockColumn2()")) RETURN
#endif

ASSOCIATE (idofobj => obj%csr%idof)
  !!
  !! start, end, stride
  !!
c = getNodeLoc(obj=idofobj, idof=(idofobj.DOFStartIndex.ivar))
row_start = c(1) ! start
c = getNodeLoc(obj=idofobj, idof=(idofobj.DOFEndIndex.ivar))
row_end = c(2) ! end
  !!
DO ii = row_start, row_end
  DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
    IF (obj%csr%JA(jj) .EQ. icolumn) &
      & obj%A(jj) = value(ii)
  END DO
END DO
  !!
END ASSOCIATE
  !!
END PROCEDURE csrMat_setBlockColumn2

!----------------------------------------------------------------------------
!                                                               setBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockColumn3
CALL SetBlockColumn( &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(obj=obj%csr%jdof, nodeNum=nodenum, &
  & ivar=jvar, idof=idof), &
  & value=value)
END PROCEDURE csrMat_setBlockColumn3

!----------------------------------------------------------------------------
!                                                               setBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockColumn4
CALL SetBlockColumn( &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(obj=obj%csr%jdof, nodeNum=nodenum, &
  & ivar=jvar, idof=idof), &
  & value=value)
END PROCEDURE csrMat_setBlockColumn4

!----------------------------------------------------------------------------
!                                                               setBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockColumn5
CALL SetBlockColumn( &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getIndex( &
    & obj=obj%csr%jdof, &
    & nodeNum=nodenum, &
    & ivar=jvar, &
    & spacecompo=spacecompo, &
    & timecompo=timecompo), &
  & value=value)
END PROCEDURE csrMat_setBlockColumn5

!----------------------------------------------------------------------------
!                                                               setBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setBlockColumn6
CALL SetBlockColumn( &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getIndex( &
    & obj=obj%csr%jdof, &
    & nodeNum=nodenum, &
    & ivar=jvar, &
    & spacecompo=spacecompo, &
    & timecompo=timecompo), &
  & value=value)
END PROCEDURE csrMat_setBlockColumn6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
