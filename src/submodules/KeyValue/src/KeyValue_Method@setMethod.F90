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

SUBMODULE(KeyValue_Method) setMethod
  !! This submodule includes implementation of method to set values in
  !! [[keyvalue_]]
USE BaseMethod
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE setKey1
  obj%Key = Key
END PROCEDURE setKey1

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE setKey2
  obj%Key = Key
END PROCEDURE setKey2

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue1
  CALL Initiate( obj, obj%Key, Value )
END PROCEDURE SetValue1

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue2
  CALL Initiate( obj, obj%Key, Value )
END PROCEDURE SetValue2

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue3
  CALL Initiate( obj, obj%Key, Value )
END PROCEDURE SetValue3

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue4
  CALL Initiate( obj, obj%Key, Value )
END PROCEDURE SetValue4

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue5
  CALL Initiate( obj, obj%Key, Value )
END PROCEDURE SetValue5

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue6
  CALL Initiate( obj, obj%Key, Value )
END PROCEDURE SetValue6

!----------------------------------------------------------------------------
!                                                                     Append
!----------------------------------------------------------------------------

MODULE PROCEDURE keyvalue_append
  TYPE(KeyValue_), ALLOCATABLE :: temp(:)
  INTEGER(I4B) :: i, tSize

  IF (.NOT. ALLOCATED(obj)) THEN
    ALLOCATE (obj(1))
    obj(1) = KeyValobj
    RETURN
  END IF

  tSize = SIZE(obj)

  DO i = 1, tSize
    IF (obj(i) .EQ. KeyValobj%Key) THEN
      obj(i) = KeyValobj
      RETURN
    END IF
  END DO

  ALLOCATE (temp(tSize + 1))

  DO i = 1, tSize
    temp(i) = obj(i)
  END DO

  temp(tSize + 1) = KeyValobj
  CALL MOVE_ALLOC(from=temp, to=obj)

END PROCEDURE keyvalue_append

END SUBMODULE setMethod
