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

SUBMODULE(CSRMatrix_GetColMethods) Methods
USE DOF_Method, ONLY: GetNodeLoc
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE InputUtility, ONLY: Input
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                               CheckColumn
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Debug checks of getColumn
!
! Checks that VALUE has at least as many entries as the matrix has
! rows, and that each column index is in 1 .. ncol. Writes an error
! message on stderr and returns isok = .FALSE. on the first failed
! check (easifem/base#1019).

#ifdef DEBUG_VER
SUBROUTINE CheckColumn(obj, iColumn, tsize, routine, isok)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  INTEGER(I4B), INTENT(IN) :: iColumn(:)
  !! column indices
  INTEGER(I4B), INTENT(IN) :: tsize
  !! size of VALUE
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT), INTENT(OUT) :: isok
  !! true if all checks pass

  isok = tsize .GE. obj%csr%nrow
  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="SIZE of VALUE should be at least the number of "// &
                  "rows of the matrix", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
    RETURN
  END IF

  isok = ALL(iColumn .GE. 1) .AND. ALL(iColumn .LE. obj%csr%ncol)
  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="iColumn should be between 1 and the number of "// &
                  "columns of the matrix", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
  END IF
END SUBROUTINE CheckColumn
#endif

!----------------------------------------------------------------------------
!                                                                 getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn1
INTEGER(I4B) :: i, j
REAL(DFP) :: alpha
LOGICAL(LGT) :: isAdd
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL CheckColumn(obj=obj, iColumn=[iColumn], tsize=SIZE(VALUE), &
                 routine="csrMat_getColumn1()", isok=isok)
IF (.NOT. isok) RETURN
#endif
  !!
isAdd = INPUT(default=.FALSE., option=addContribution)
  !!
IF (isAdd) THEN
    !!
  alpha = INPUT(default=1.0_DFP, option=scale)
    !!
  DO i = 1, obj%csr%nrow
      !!
    DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
        !!
      IF (obj%csr%JA(j) .EQ. iColumn) THEN
        value(i) = value(i) + alpha * obj%A(j)
        EXIT
      END IF
        !!
    END DO
      !!
  END DO
    !!
ELSE
    !!
  DO i = 1, obj%csr%nrow
      !!
    value(i) = 0.0_DFP
      !!
    DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
      IF (obj%csr%JA(j) .EQ. iColumn) THEN
        value(i) = obj%A(j)
        EXIT
      END IF
    END DO
      !!
  END DO
    !!
END IF
  !!
END PROCEDURE csrMat_getColumn1

!----------------------------------------------------------------------------
!                                                                 getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn1b
INTEGER(I4B) :: i, j, k
REAL(DFP) :: alpha
LOGICAL(LGT) :: isAdd
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL CheckColumn(obj=obj, iColumn=iColumn, tsize=SIZE(VALUE), &
                 routine="csrMat_getColumn1b()", isok=isok)
IF (.NOT. isok) RETURN
#endif
  !!
isAdd = INPUT(default=.FALSE., option=addContribution)
  !!
IF (isAdd) THEN
    !!
  alpha = INPUT(default=1.0_DFP, option=scale)
    !!
  DO i = 1, obj%csr%nrow
    DO k = 1, size(iColumn)
      DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
        IF (obj%csr%JA(j) .EQ. iColumn(k)) THEN
          value(i) = value(i) + alpha * obj%A(j)
          EXIT
        END IF
      END DO
    END DO
  END DO
    !!
ELSE
    !!
  DO i = 1, obj%csr%nrow
    value(i) = 0.0_DFP
    DO k = 1, size(iColumn)
      DO j = obj%csr%IA(i), obj%csr%IA(i + 1) - 1
        IF (obj%csr%JA(j) .EQ. iColumn(k)) THEN
          value(i) = value(i) + obj%A(j)
          EXIT
        END IF
      END DO
    END DO
  END DO
    !!
END IF
  !!
END PROCEDURE csrMat_getColumn1b

!----------------------------------------------------------------------------
!                                                                   getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn2
CALL GetColumn(obj=obj, &
  & iColumn=getNodeLoc(obj=obj%csr%jdof, idof=idof, nodenum=nodenum), &
  & value=value, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE csrMat_getColumn2

!----------------------------------------------------------------------------
!                                                                   getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn3
CALL GetColumn(obj=obj, &
  & iColumn=getNodeLoc(obj=obj%csr%jdof,  &
    & ivar=ivar, idof=idof, nodenum=nodenum), &
  & value=value, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE csrMat_getColumn3

!----------------------------------------------------------------------------
!                                                                   getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn4
CALL GetColumn(obj=obj, &
  & iColumn=getNodeLoc(obj=obj%csr%jdof,  &
  & ivar=ivar, spacecompo=spacecompo, &
  & timecompo=timecompo, nodenum=nodenum), &
  & value=value, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE csrMat_getColumn4

!----------------------------------------------------------------------------
!                                                                   getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn5
  !!
CALL GetColumn(obj=obj, &
  & iColumn=getNodeLoc( &
  & obj=obj%csr%jdof,  &
  & nodenum=nodenum, &
  & ivar=ivar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo), &
  & value=value, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getColumn5

!----------------------------------------------------------------------------
!                                                                   getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn6
  !!
CALL GetColumn(obj=obj, &
  & iColumn=getNodeLoc( &
  & obj=obj%csr%jdof,  &
  & nodenum=nodenum, &
  & ivar=ivar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo), &
  & value=value, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getColumn6

!----------------------------------------------------------------------------
!                                                                   getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn7
  !!
CALL GetColumn(obj=obj, &
  & iColumn=getNodeLoc( &
  & obj=obj%csr%jdof,  &
  & ivar=ivar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo, &
  & nodenum=nodenum), &
  & value=value, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getColumn7

!----------------------------------------------------------------------------
!                                                                   getColumn
!----------------------------------------------------------------------------

MODULE PROCEDURE csrMat_getColumn8
  !!
CALL GetColumn(obj=obj, &
  & iColumn=getNodeLoc( &
  & obj=obj%csr%jdof,  &
  & ivar=ivar, &
  & spacecompo=spacecompo, &
  & timecompo=timecompo, &
  & nodenum=nodenum), &
  & value=value, &
  & scale=scale, &
  & addContribution=addContribution)
  !!
END PROCEDURE csrMat_getColumn8

END SUBMODULE Methods
