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

SUBMODULE(CSRMatrix_GetBlockColMethods) Methods
USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           IsBlockColumnOK
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Debug checks of getBlockColumn
!
! Checks the range of each column index and of ivar, the storage
! format of the row DOF, and that VALUE reaches the last row of ivar.
! Writes an error message on stderr and returns .FALSE. on the first
! failed check (easifem/base#1019).

#ifdef DEBUG_VER
FUNCTION IsBlockColumnOK(obj, ivar, icolumn, tsize, routine) RESULT(isok)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  INTEGER(I4B), INTENT(IN) :: ivar
  !! physical variable of the row DOF
  INTEGER(I4B), INTENT(IN) :: icolumn(:)
  !! column indices
  INTEGER(I4B), INTENT(IN) :: tsize
  !! size of VALUE
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT) :: isok
  !! true if all checks pass

  CHARACTER(:), ALLOCATABLE :: msg

  isok = .FALSE.
  IF (ANY(icolumn .LT. 1) .OR. ANY(icolumn .GT. SIZE(obj, 2))) THEN
    msg = "icolumn is out of bound"
  ELSE IF (ivar .LT. 1 .OR. ivar .GT. (.tNames.obj%csr%idof)) THEN
    msg = "ivar is out of bound"
  ELSE IF ((obj.StorageFMT.1) .NE. FMT_DOF) THEN
    msg = "storage format of the row DOF should be FMT_DOF"
  ELSE IF (tsize .LT. LastRowOfVar(obj, ivar)) THEN
    msg = "SIZE of VALUE is less than the last row of ivar"
  ELSE
    isok = .TRUE.
    RETURN
  END IF

  CALL ErrorMsg(msg=msg, file=__FILE__, routine=routine, line=__LINE__, &
                unitno=stderr)
END FUNCTION IsBlockColumnOK

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Last row of the physical variable ivar of the row DOF

FUNCTION LastRowOfVar(obj, ivar) RESULT(ans)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  INTEGER(I4B), INTENT(IN) :: ivar
  !! physical variable of the row DOF, a valid index
  INTEGER(I4B) :: ans
  !! last row of ivar

  INTEGER(I4B) :: c(3)

  c = getNodeLoc(obj=obj%csr%idof, idof=(obj%csr%idof.DOFEndIndex.ivar))
  ans = c(2)
END FUNCTION LastRowOfVar
#endif

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn1
INTEGER(I4B) :: jj, ii, c(3), row_start, row_end
REAL(DFP) :: alpha
LOGICAL(LGT) :: isAdd

#ifdef DEBUG_VER
IF (.NOT. IsBlockColumnOK(obj=obj, ivar=ivar, icolumn=[icolumn], &
                          tsize=SIZE(VALUE), &
                          routine="csrMat_getBlockColumn1()")) RETURN
#endif
  !!
  !! start, end, stride
  !!
c = getNodeLoc(obj=obj%csr%idof, idof=(obj%csr%idof.DOFStartIndex.ivar))
row_start = c(1) ! start
c = getNodeLoc(obj=obj%csr%idof, idof=(obj%csr%idof.DOFEndIndex.ivar))
row_end = c(2) ! end
  !!
isAdd = INPUT(default=.FALSE., option=addContribution)
  !!
IF (isAdd) THEN
    !!
    !!
    !!
  alpha = INPUT(Default=1.0_DFP, Option=scale)
    !!
  DO ii = row_start, row_end
    DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      IF (obj%csr%JA(jj) .EQ. icolumn) THEN
        VALUE(ii) = VALUE(ii) + alpha * obj%A(jj)
        EXIT
      END IF
    END DO
  END DO
    !!
    !!
    !!
ELSE
    !!
  DO ii = row_start, row_end
    VALUE(ii) = 0.0_DFP
    DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
      IF (obj%csr%JA(jj) .EQ. icolumn) THEN
        VALUE(ii) = obj%A(jj)
        EXIT
      END IF
    END DO
  END DO
    !!
END IF
  !!
END PROCEDURE csrMat_getBlockColumn1

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn1b
INTEGER(I4B) :: ii, jj, kk, c(3), row_start, row_end
REAL(DFP) :: alpha
LOGICAL(LGT) :: isAdd

#ifdef DEBUG_VER
IF (.NOT. IsBlockColumnOK(obj=obj, ivar=ivar, icolumn=icolumn, &
                          tsize=SIZE(VALUE), &
                          routine="csrMat_getBlockColumn1b()")) RETURN
#endif
  !!
  !! start, end, stride
  !!
c = getNodeLoc(obj=obj%csr%idof, idof=(obj%csr%idof.DOFStartIndex.ivar))
row_start = c(1) ! start
c = getNodeLoc(obj=obj%csr%idof, idof=(obj%csr%idof.DOFEndIndex.ivar))
row_end = c(2) ! end
  !!
isAdd = INPUT(default=.FALSE., option=addContribution)
  !!
IF (isAdd) THEN
    !!
  alpha = INPUT(Default=1.0_DFP, Option=scale)
    !!
  DO ii = row_start, row_end
    DO kk = 1, SIZE(icolumn)
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        IF (obj%csr%JA(jj) .EQ. icolumn(kk)) THEN
          VALUE(ii) = VALUE(ii) + alpha * obj%A(jj)
          EXIT
        END IF
      END DO
    END DO
  END DO
    !!
ELSE
    !!
  DO ii = row_start, row_end
    VALUE(ii) = 0.0_DFP
    DO kk = 1, SIZE(icolumn)
      DO jj = obj%csr%IA(ii), obj%csr%IA(ii + 1) - 1
        IF (obj%csr%JA(jj) .EQ. icolumn(kk)) THEN
          VALUE(ii) = VALUE(ii) + obj%A(jj)
          EXIT
        END IF
      END DO
    END DO
  END DO
    !!
END IF
  !!
END PROCEDURE csrMat_getBlockColumn1b

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn2
  !!
CALL getBlockColumn(  &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc( &
  & obj=obj%csr%jdof, &
  & nodeNum=nodenum, &
  & idof=idof), &
  & VALUE=VALUE, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getBlockColumn2

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn3
  !!
CALL getBlockColumn( &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(&
  & obj=obj%csr%jdof, &
  & nodeNum=nodenum, &
  & ivar=jvar, &
  & idof=idof), &
  & VALUE=VALUE, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getBlockColumn3

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn4
  !!
CALL getBlockColumn(  &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(&
  & obj=obj%csr%jdof, &
  & nodeNum=nodenum, &
  & ivar=jvar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo), &
  & VALUE=VALUE, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getBlockColumn4

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn5
  !!
CALL getBlockColumn(  &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(&
  & obj=obj%csr%jdof, &
  & nodeNum=nodenum, &
  & ivar=jvar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo), &
  & VALUE=VALUE, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getBlockColumn5

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn6
  !!
CALL getBlockColumn(  &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(&
  & obj=obj%csr%jdof, &
  & nodeNum=nodenum, &
  & ivar=jvar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo), &
  & VALUE=VALUE, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getBlockColumn6

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn7
  !!
CALL getBlockColumn(  &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(&
  & obj=obj%csr%jdof, &
  & nodeNum=nodenum, &
  & ivar=jvar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo), &
  & VALUE=VALUE, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getBlockColumn7

!----------------------------------------------------------------------------
!                                                            getBlockColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getBlockColumn8
  !!
CALL getBlockColumn(  &
  & obj=obj, &
  & ivar=ivar, &
  & icolumn=getNodeLoc(&
  & obj=obj%csr%jdof, &
  & nodeNum=nodenum, &
  & ivar=jvar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo), &
  & VALUE=VALUE, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getBlockColumn8

END SUBMODULE Methods
