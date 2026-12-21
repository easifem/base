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

! authors: Vikas Sharma, Ph. D.
! date: 14 July 2021
! summary: This submodule contains the methods for sparse matrix

SUBMODULE(CSRMatrix_GetRowMethods) Methods
USE DOF_Method, ONLY: GetNodeLoc
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE InputUtility, ONLY: Input
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                  CheckRow
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-08
! summary: Debug checks of GetRow
!
! Checks that VALUE has at least as many entries as the matrix has
! columns, and that each row index is in 1 .. nrow. Writes an error
! message on stderr and returns isok = .FALSE. on the first failed
! check (easifem/base#1019).

#ifdef DEBUG_VER
SUBROUTINE CheckRow(obj, irow, tsize, routine, isok)
  TYPE(CSRMatrix_), INTENT(IN) :: obj
  !! sparse matrix
  INTEGER(I4B), INTENT(IN) :: irow(:)
  !! row indices
  INTEGER(I4B), INTENT(IN) :: tsize
  !! size of VALUE
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  LOGICAL(LGT), INTENT(OUT) :: isok
  !! true if all checks pass

  isok = tsize .GE. obj%csr%ncol
  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="SIZE of VALUE should be at least the number of "// &
                  "columns of the matrix", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
    RETURN
  END IF

  isok = ALL(irow .GE. 1) .AND. ALL(irow .LE. obj%csr%nrow)
  IF (.NOT. isok) THEN
    CALL ErrorMsg(msg="irow should be between 1 and the number of "// &
                  "rows of the matrix", &
                  file=__FILE__, routine=routine, line=__LINE__, &
                  unitno=stderr)
  END IF
END SUBROUTINE CheckRow
#endif

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow1
INTEGER(I4B) :: a, b
REAL(DFP) :: alpha
LOGICAL(LGT) :: isAdd
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL CheckRow(obj=obj, irow=[irow], tsize=SIZE(VALUE), &
              routine="obj_GetRow1()", isok=isok)
IF (.NOT. isok) RETURN
#endif

a = obj%csr%IA(irow)
b = obj%csr%IA(irow + 1) - 1
isAdd = INPUT(default=.FALSE., option=addContribution)

IF (isAdd) THEN
  alpha = INPUT(Default=1.0_DFP, Option=scale)
  VALUE(obj%csr%JA(a:b)) = VALUE(obj%csr%JA(a:b)) + alpha * obj%A(a:b)
ELSE
  VALUE = 0.0_DFP
  VALUE(obj%csr%JA(a:b)) = obj%A(a:b)
END IF

END PROCEDURE obj_GetRow1

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow1b
INTEGER(I4B) :: a, b, ii
REAL(DFP) :: alpha
LOGICAL(LGT) :: isAdd
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

#ifdef DEBUG_VER
CALL CheckRow(obj=obj, irow=irow, tsize=SIZE(VALUE), &
              routine="obj_GetRow1b()", isok=isok)
IF (.NOT. isok) RETURN
#endif

isAdd = INPUT(default=.FALSE., option=addContribution)

IF (isAdd) THEN
  alpha = INPUT(Default=1.0_DFP, Option=scale)
  DO ii = 1, SIZE(irow)
    a = obj%csr%IA(irow(ii))
    b = obj%csr%IA(irow(ii) + 1) - 1
    VALUE(obj%csr%JA(a:b)) = VALUE(obj%csr%JA(a:b)) + alpha * obj%A(a:b)
  END DO
ELSE
  VALUE = 0.0_DFP
  DO ii = 1, SIZE(irow)
    a = obj%csr%IA(irow(ii))
    b = obj%csr%IA(irow(ii) + 1) - 1
    VALUE(obj%csr%JA(a:b)) = VALUE(obj%csr%JA(a:b)) + obj%A(a:b)
  END DO
END IF
END PROCEDURE obj_GetRow1b

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow2
CALL GetRow(obj=obj, &
  & irow=GetNodeLoc( &
  & obj=obj%csr%idof, &
  & idof=idof, &
  & nodenum=nodenum), &
  & VALUE=VALUE, scale=scale, addContribution=addContribution)
END PROCEDURE obj_GetRow2

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow3
CALL GetRow(obj=obj, &
  & irow=GetNodeLoc( &
  & obj=obj%csr%idof, &
  & ivar=ivar, &
  & idof=idof, &
  & nodenum=nodenum), &
  & VALUE=VALUE, scale=scale, addContribution=addContribution)
END PROCEDURE obj_GetRow3

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow4
CALL GetRow(obj=obj, &
  & irow=GetNodeLoc( &
  & obj=obj%csr%idof, &
  & ivar=ivar, &
  & spacecompo=spacecompo,&
  & timecompo=timecompo, &
  & nodenum=nodenum), &
  & VALUE=VALUE, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE obj_GetRow4

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow5
CALL GetRow(obj=obj, &
  & irow=GetNodeLoc( &
  & obj=obj%csr%idof, &
  & ivar=ivar, &
  & spacecompo=spacecompo,&
  & timecompo=timecompo, &
  & nodenum=nodenum), &
  & VALUE=VALUE, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE obj_GetRow5

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow6
CALL GetRow(obj=obj, &
  & irow=GetNodeLoc( &
  & obj=obj%csr%idof, &
  & ivar=ivar, &
  & spacecompo=spacecompo,&
  & timecompo=timecompo, &
  & nodenum=nodenum), &
  & VALUE=VALUE, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE obj_GetRow6

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow7
CALL GetRow(obj=obj, &
  & irow=GetNodeLoc( &
  & obj=obj%csr%idof, &
  & ivar=ivar, &
  & spacecompo=spacecompo,&
  & timecompo=timecompo, &
  & nodenum=nodenum), &
  & VALUE=VALUE, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE obj_GetRow7

!----------------------------------------------------------------------------
!                                                                   GetRow
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetRow8
CALL GetRow(obj=obj, &
  & irow=GetNodeLoc( &
  & obj=obj%csr%idof, &
  & ivar=ivar, &
  & spacecompo=spacecompo,&
  & timecompo=timecompo, &
  & nodenum=nodenum), &
  & VALUE=VALUE, scale=scale, &
  & addContribution=addContribution)
END PROCEDURE obj_GetRow8

!----------------------------------------------------------------------------
!                                                              GetCompactRow_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCompactRow_
INTEGER(I4B) :: a, ii
#ifdef DEBUG_VER
LOGICAL(LGT) :: isok
#endif

tsize = 0

#ifdef DEBUG_VER
isok = (irow .GE. 1) .AND. (irow .LE. obj%csr%nrow)
IF (.NOT. isok) THEN
  CALL ErrorMsg(msg="irow should be between 1 and the number of "// &
                "rows of the matrix", &
                file=__FILE__, routine="obj_GetCompactRow_()", &
                line=__LINE__, unitno=stderr)
  RETURN
END IF

ii = obj%csr%IA(irow + 1) - obj%csr%IA(irow)
isok = (SIZE(VALUE) .GE. ii) .AND. (SIZE(icol) .GE. ii)
IF (.NOT. isok) THEN
  CALL ErrorMsg(msg="SIZE of VALUE and icol should be at least the "// &
                "number of entries in the row", &
                file=__FILE__, routine="obj_GetCompactRow_()", &
                line=__LINE__, unitno=stderr)
  RETURN
END IF
#endif

a = obj%csr%IA(irow) - 1
tsize = obj%csr%IA(irow + 1) - obj%csr%IA(irow)

DO ii = 1, tsize
  VALUE(ii) = obj%A(a + ii)
  icol(ii) = obj%csr%JA(a + ii)
END DO
END PROCEDURE obj_GetCompactRow_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
