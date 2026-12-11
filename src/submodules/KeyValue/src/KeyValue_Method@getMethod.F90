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

SUBMODULE(KeyValue_Method) getMethod
  !! This submodule includes implementation of method to set values in
  !! [[keyvalue_]]
USE BaseMethod
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                     getKey
!----------------------------------------------------------------------------

MODULE PROCEDURE getKey1
  Key = TRIM( obj%Key%Raw )
END PROCEDURE getKey1

!----------------------------------------------------------------------------
!                                                                     getKey
!----------------------------------------------------------------------------

MODULE PROCEDURE getKey2
  Key = obj%Key
END PROCEDURE getKey2

!----------------------------------------------------------------------------
!                                                                 CheckValue
!----------------------------------------------------------------------------

#ifdef DEBUG_VER
! Stops when the value cannot be read with the given rank and kind.
! It is pure, so it uses ERROR STOP and not ErrorMsg.
! An integer entry can be read as real, because nothing is lost.
PURE SUBROUTINE CheckValue(obj, valueRank, isInteger)
  CLASS(KeyValue_), INTENT(IN) :: obj
  !! the object to read
  INTEGER(I4B), INTENT(IN) :: valueRank
  !! rank of the requested value: 0, 1 or 2
  LOGICAL(LGT), INTENT(IN) :: isInteger
  !! .TRUE. if the requested value is an integer

  IF (.NOT. ALLOCATED(obj%VALUE)) THEN
    ERROR STOP "KeyValue_Method@getMethod.F90:GetValue: "// &
      "value is not allocated"
  END IF

  ! Real_Rank_0 to Real_Rank_2 are 0 to 2, Int_Rank_0 to Int_Rank_2 are 3 to 5
  IF (MOD(obj%DataType, INT_RANK_0) .NE. valueRank) THEN
    ERROR STOP "KeyValue_Method@getMethod.F90:GetValue: "// &
      "rank does not match DataType"
  END IF

  IF (isInteger .AND. (obj%DataType .LT. INT_RANK_0)) THEN
    ERROR STOP "KeyValue_Method@getMethod.F90:GetValue: "// &
      "real value is read as integer"
  END IF
END SUBROUTINE CheckValue
#endif

!----------------------------------------------------------------------------
!                                                                   getValue
!----------------------------------------------------------------------------

MODULE PROCEDURE getValue1
#ifdef DEBUG_VER
  CALL CheckValue(obj, 0_I4B, .FALSE._LGT)
#endif
  Value = obj%Value( 1, 1 )
END PROCEDURE getValue1

!----------------------------------------------------------------------------
!                                                                   getValue
!----------------------------------------------------------------------------

MODULE PROCEDURE getValue2
#ifdef DEBUG_VER
  CALL CheckValue(obj, 1_I4B, .FALSE._LGT)
#endif
  Value = obj%Value( :, 1 )
END PROCEDURE getValue2

!----------------------------------------------------------------------------
!                                                                   getValue
!----------------------------------------------------------------------------

MODULE PROCEDURE getValue3
#ifdef DEBUG_VER
  CALL CheckValue(obj, 2_I4B, .FALSE._LGT)
#endif
  Value = obj%Value
END PROCEDURE getValue3

!----------------------------------------------------------------------------
!                                                                   getValue
!----------------------------------------------------------------------------

MODULE PROCEDURE getValue4
#ifdef DEBUG_VER
  CALL CheckValue(obj, 0_I4B, .TRUE._LGT)
#endif
  Value = INT( obj%Value( 1, 1 ) )
END PROCEDURE getValue4

!----------------------------------------------------------------------------
!                                                                   getValue
!----------------------------------------------------------------------------

MODULE PROCEDURE getValue5
#ifdef DEBUG_VER
  CALL CheckValue(obj, 1_I4B, .TRUE._LGT)
#endif
  Value = INT( obj%Value( :, 1 ) )
END PROCEDURE getValue5

!----------------------------------------------------------------------------
!                                                                   getValue
!----------------------------------------------------------------------------

MODULE PROCEDURE getValue6
#ifdef DEBUG_VER
  CALL CheckValue(obj, 2_I4B, .TRUE._LGT)
#endif
  Value = INT( obj%Value )
END PROCEDURE getValue6

!----------------------------------------------------------------------------
!                                                                     INDEX
!----------------------------------------------------------------------------

MODULE PROCEDURE Index1
  INTEGER( I4B ) :: I
  Ans = 0
  DO I = 1, SIZE( obj )
    IF( obj( I ) .EQ. Key  ) THEN
      Ans = I
      EXIT
    END IF
  END DO
END PROCEDURE Index1

!----------------------------------------------------------------------------
!                                                                     INDEX
!----------------------------------------------------------------------------

MODULE PROCEDURE Index2
  INTEGER( I4B ) :: I
  Ans = 0
  DO I = 1, SIZE( obj )
    IF( obj( I ) .EQ. Key  ) THEN
      Ans = I
      EXIT
    END IF
  END DO
END PROCEDURE Index2

!----------------------------------------------------------------------------
!                                                                   Present
!----------------------------------------------------------------------------

MODULE PROCEDURE Present1
  INTEGER( I4B ) :: I
  Ans = .FALSE.
  DO I = 1, SIZE( obj )
    IF( obj( I ) .EQ. Key  ) THEN
      Ans = .TRUE.
      EXIT
    END IF
  END DO
END PROCEDURE Present1

!----------------------------------------------------------------------------
!                                                                   Present
!----------------------------------------------------------------------------

MODULE PROCEDURE Present2
  INTEGER( I4B ) :: I
  Ans = .FALSE.
  DO I = 1, SIZE( obj )
    IF( obj( I ) .EQ. Key  ) THEN
      Ans = .TRUE.
      EXIT
    END IF
  END DO
END PROCEDURE Present2

!----------------------------------------------------------------------------
!                                                                  Contains
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains1
  INTEGER( I4B ) :: I

  Ans = .FALSE.
  DO I = 1, SIZE( obj )
    IF( obj( I ) .EQ. Key  ) THEN
      Ans = .TRUE.
      EXIT
    END IF
  END DO

END PROCEDURE Contains1

!----------------------------------------------------------------------------
!                                                                  Contains
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains2
  INTEGER( I4B ) :: I
  Ans = .FALSE.
  DO I = 1, SIZE( obj )
    IF( obj( I ) .EQ. Key  ) THEN
      Ans = .TRUE.
      EXIT
    END IF
  END DO
END PROCEDURE Contains2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE getMethod
