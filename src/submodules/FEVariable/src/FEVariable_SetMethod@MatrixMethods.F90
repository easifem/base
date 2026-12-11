! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

#define _EXPAND_VAL_ MatrixExpandVal

SUBMODULE(FEVariable_SetMethod) MatrixMethods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                            MatrixExpandVal
!----------------------------------------------------------------------------

#include "./include/set_expand_val.F90"

!----------------------------------------------------------------------------
!                                                                        Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set7
INTEGER(I4B) :: ii, jj, cnt

obj%s(1:2) = SHAPE(val)
obj%len = obj%s(1) * obj%s(2)
CALL MatrixExpandVal(obj)

cnt = 0

IF (addContribution) THEN
  DO jj = 1, obj%s(2)
    DO ii = 1, obj%s(1)
      cnt = cnt + 1
      obj%val(cnt) = obj%val(cnt) + scale * val(ii, jj)
    END DO
  END DO
ELSE
  DO jj = 1, obj%s(2)
    DO ii = 1, obj%s(1)
      cnt = cnt + 1
      obj%val(cnt) = scale * val(ii, jj)
    END DO
  END DO
END IF
obj%varType = fevaropt%constant
obj%tshape = 2
END PROCEDURE obj_Set7

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set8
INTEGER(I4B) :: ii, jj, kk, cnt

obj%s(1:3) = SHAPE(val)
obj%len = obj%s(1) * obj%s(2) * obj%s(3)
CALL MatrixExpandVal(obj)

cnt = 0
IF (addContribution) THEN
  DO kk = 1, obj%s(3)
    DO jj = 1, obj%s(2)
      DO ii = 1, obj%s(1)
        cnt = cnt + 1
        obj%val(cnt) = obj%val(cnt) + scale * val(ii, jj, kk)
      END DO
    END DO
  END DO
ELSE
  DO kk = 1, obj%s(3)
    DO jj = 1, obj%s(2)
      DO ii = 1, obj%s(1)
        cnt = cnt + 1
        obj%val(cnt) = scale * val(ii, jj, kk)
      END DO
    END DO
  END DO
END IF
obj%varType = fevaropt%space
obj%tshape = 3
END PROCEDURE obj_Set8

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set9
INTEGER(I4B) :: ii, jj, kk, ll, cnt

obj%s(1:4) = SHAPE(val)
obj%len = obj%s(1) * obj%s(2) * obj%s(3) * obj%s(4)
CALL MatrixExpandVal(obj)

cnt = 0
IF (addContribution) THEN
  DO ll = 1, obj%s(4)
    DO kk = 1, obj%s(3)
      DO jj = 1, obj%s(2)
        DO ii = 1, obj%s(1)
          cnt = cnt + 1
          obj%val(cnt) = obj%val(cnt) + scale * val(ii, jj, kk, ll)
        END DO
      END DO
    END DO
  END DO
ELSE
  DO ll = 1, obj%s(4)
    DO kk = 1, obj%s(3)
      DO jj = 1, obj%s(2)
        DO ii = 1, obj%s(1)
          cnt = cnt + 1
          obj%val(cnt) = scale * val(ii, jj, kk, ll)
        END DO
      END DO
    END DO
  END DO
END IF
obj%varType = fevaropt%SpaceTime
obj%tshape = 4
END PROCEDURE obj_Set9

!----------------------------------------------------------------------------
!                                                                         Set
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Set12
INTEGER(I4B) :: ii, jj, kk, cnt

obj%s(1:3) = SHAPE(val)
obj%len = obj%s(1) * obj%s(2) * obj%s(3)
CALL MatrixExpandVal(obj)

cnt = 0
IF (addContribution) THEN
  DO kk = 1, obj%s(3)
    DO jj = 1, obj%s(2)
      DO ii = 1, obj%s(1)
        cnt = cnt + 1
        obj%val(cnt) = obj%val(cnt) + scale * val(ii, jj, kk)
      END DO
    END DO
  END DO
ELSE
  DO kk = 1, obj%s(3)
    DO jj = 1, obj%s(2)
      DO ii = 1, obj%s(1)
        cnt = cnt + 1
        obj%val(cnt) = scale * val(ii, jj, kk)
      END DO
    END DO
  END DO
END IF

obj%varType = fevaropt%time
obj%tshape = 3
END PROCEDURE obj_Set12

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE MatrixMethods

#undef _EXPAND_VAL_
