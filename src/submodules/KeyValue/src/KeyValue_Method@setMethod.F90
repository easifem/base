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
  obj%DataType = REAL_RANK_0
  obj%VALUE = RESHAPE([VALUE], [1, 1])
END PROCEDURE SetValue1

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue2
  obj%DataType = REAL_RANK_1
  obj%VALUE = RESHAPE(VALUE, [SIZE(VALUE), 1])
END PROCEDURE SetValue2

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue3
  obj%DataType = REAL_RANK_2
  obj%VALUE = VALUE
END PROCEDURE SetValue3

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue4
  obj%DataType = INT_RANK_0
  obj%VALUE = REAL(RESHAPE([VALUE], [1, 1]), DFP)
END PROCEDURE SetValue4

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue5
  obj%DataType = INT_RANK_1
  obj%VALUE = REAL(RESHAPE(VALUE, [SIZE(VALUE), 1]), DFP)
END PROCEDURE SetValue5

!----------------------------------------------------------------------------
!                                                                   setValue
!----------------------------------------------------------------------------

MODULE PROCEDURE SetValue6
  obj%DataType = INT_RANK_2
  obj%VALUE = REAL(VALUE, DFP)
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
