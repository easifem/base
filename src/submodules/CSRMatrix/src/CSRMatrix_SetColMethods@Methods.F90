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

SUBMODULE(CSRMatrix_SetColMethods) Methods
USE DOF_Method, ONLY: GetNodeLoc
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: stderr
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                             IsSetColumnOK
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Debug checks of setColumn
!
! Checks the size of VALUE and both bounds of each column index, one
! check at a time, so that the message names the failed check. Writes
! an error message on stderr and returns .FALSE. on the first failed
! check (easifem/base#1020).

#ifdef DEBUG_VER
FUNCTION IsSetColumnOK(obj, icolumn, tsize, routine) RESULT(isok)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  INTEGER(I4B), INTENT(IN) :: icolumn(:)
  !! column indices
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
  ELSE IF (ANY(icolumn .LT. 1) .OR. ANY(icolumn .GT. obj%csr%ncol)) THEN
    msg = "icolumn is out of bound"
  ELSE
    isok = .TRUE.
    RETURN
  END IF

  CALL ErrorMsg(msg=msg, file=__FILE__, routine=routine, line=__LINE__, &
                unitno=stderr)
END FUNCTION IsSetColumnOK
#endif

!----------------------------------------------------------------------------
!                                                                  setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn1
INTEGER(I4B) :: i, j

#ifdef DEBUG_VER
IF (.NOT. IsSetColumnOK(obj=obj, icolumn=[icolumn], tsize=SIZE(VALUE), &
                        routine="csrMat_setColumn1()")) RETURN
#endif

DO i = 1, obj%csr%nrow
  DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
    IF (obj%csr%JA(j) .EQ. icolumn) THEN
      obj%A(j) = value(i)
      EXIT
    END IF
  END DO
END DO
  !!
END PROCEDURE csrMat_setColumn1

!----------------------------------------------------------------------------
!                                                                  setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn1b
INTEGER(I4B) :: i, j, k

#ifdef DEBUG_VER
IF (.NOT. IsSetColumnOK(obj=obj, icolumn=icolumn, tsize=SIZE(VALUE), &
                        routine="csrMat_setColumn1b()")) RETURN
#endif

DO i = 1, obj%csr%nrow
  DO k = 1, SIZE(icolumn)
    DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
      IF (obj%csr%JA(j) .EQ. icolumn(k)) THEN
        obj%A(j) = value(i)
        EXIT
      END IF
    END DO
  END DO
END DO
  !!
END PROCEDURE csrMat_setColumn1b

!----------------------------------------------------------------------------
!                                                                  setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn2
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & idof=idof), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn2

!----------------------------------------------------------------------------
!                                                                 setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn3
INTEGER(I4B) :: i, j

#ifdef DEBUG_VER
IF (.NOT. IsSetColumnOK(obj=obj, icolumn=[icolumn], tsize=obj%csr%nrow, &
                        routine="csrMat_setColumn3()")) RETURN
#endif

! a row stores a column at most once: stop at the first match
DO i = 1, obj%csr%nrow
  rowLoop: DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
    IF (obj%csr%JA(j) .EQ. icolumn) THEN
      obj%A(j) = VALUE
      EXIT rowLoop
    END IF
  END DO rowLoop
END DO

END PROCEDURE csrMat_setColumn3

!----------------------------------------------------------------------------
!                                                                 setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn3b
INTEGER(I4B) :: i, j, k

#ifdef DEBUG_VER
IF (.NOT. IsSetColumnOK(obj=obj, icolumn=icolumn, tsize=obj%csr%nrow, &
                        routine="csrMat_setColumn3b()")) RETURN
#endif

DO i = 1, obj%csr%nrow
  DO k = 1, SIZE(icolumn)
    DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
      IF (obj%csr%JA(j) .EQ. icolumn(k)) THEN
        obj%A(j) = value
        EXIT
      END IF
    END DO
  END DO
END DO
  !!
END PROCEDURE csrMat_setColumn3b

!----------------------------------------------------------------------------
!                                                                  setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn4
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & idof=idof),&
  & value=value)
  !!
END PROCEDURE csrMat_setColumn4

!----------------------------------------------------------------------------
!                                                                  setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn5
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, idof=idof), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn5

!----------------------------------------------------------------------------
!                                                                  setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn6
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & idof=idof), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn6

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn7
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
                & obj=obj%csr%jdof, &
                & nodenum=nodenum, &
                & ivar=ivar, &
                & spacecompo=spacecompo, &
                & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn7

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn8
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn8

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn9
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn9

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn10
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn10

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn11
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn11

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn12
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn12

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn13
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn13

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn14
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn14

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn15
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn15

!----------------------------------------------------------------------------
!                                                                    setColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_setColumn16
  !!
CALL SetColumn(obj=obj, &
  & icolumn=getNodeLoc( &
              & obj=obj%csr%jdof, &
              & nodenum=nodenum, &
              & ivar=ivar, &
              & spacecompo=spacecompo, &
              & timecompo=timecompo), &
  & value=value)
  !!
END PROCEDURE csrMat_setColumn16

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
