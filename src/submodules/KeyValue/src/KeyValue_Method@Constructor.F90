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

!> author: Vikas Sharma, Ph. D.
! date: 	4 March 2021
! summary: This submodule contains implementation of construction methods [[keyvalue_]]

SUBMODULE(KeyValue_Method) Constructor
USE Display_Method, ONLY: BlankLines
! Renamed, because it conflicts with the generic Display of the module
USE Display_Method, ONLY: ShowValue => Display
USE GlobalData, ONLY: stdout
IMPLICIT NONE

CONTAINS
!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate1
  obj%DataType = Real_Rank_0
  obj%Key = Key
  obj%Value = RESHAPE( [Value], [1,1] )
END PROCEDURE Initiate1

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate2
  obj%DataType = Real_Rank_0
  obj%Key = Key
  obj%Value = RESHAPE( [Value], [1,1] )
END PROCEDURE Initiate2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate3
  obj%DataType =  Real_Rank_1
  obj%Key = Key
  obj%Value = RESHAPE( Value, [SIZE( Value ), 1] )
END PROCEDURE Initiate3

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate4
  obj%DataType = Real_Rank_1
  obj%Key = Key
  obj%Value = RESHAPE( Value, [SIZE( Value ), 1] )
END PROCEDURE Initiate4

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate5
  obj%DataType = Real_Rank_2
  obj%Key = Key
  obj%Value = Value
END PROCEDURE Initiate5

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate6
  obj%DataType = Real_Rank_2
  obj%Key = Key
  obj%Value = Value
END PROCEDURE Initiate6

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate7
  obj%DataType = Int_Rank_0
  obj%Key = Key
  obj%Value = RESHAPE( [Value], [1,1] )
END PROCEDURE Initiate7

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate8
  obj%DataType = Int_Rank_0
  obj%Key = Key
  obj%Value = REAL( RESHAPE( [Value], [1,1] ), DFP )
END PROCEDURE Initiate8

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate9
  obj%DataType = Int_Rank_1
  obj%Key = Key
  obj%Value = REAL( RESHAPE( Value, [SIZE( Value ), 1 ] ), DFP )
END PROCEDURE Initiate9

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate10
  obj%DataType = Int_Rank_1
  obj%Key = Key
  obj%Value = REAL( RESHAPE( Value, [SIZE( Value ), 1 ] ), DFP )
END PROCEDURE Initiate10

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate11
  obj%DataType = Int_Rank_2
  obj%Key = Key
  obj%Value = REAL( Value, DFP )
END PROCEDURE Initiate11

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate12
  obj%DataType = Int_Rank_2
  obj%Key = Key
  obj%Value = REAL( Value, DFP )
END PROCEDURE Initiate12

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate13
  obj%DataType = obj2%DataType

  ! The assignment of String does nothing when the source is not set
  IF (ALLOCATED(obj2%Key%raw)) THEN
    obj%Key = obj2%Key
  ELSE IF (ALLOCATED(obj%Key%raw)) THEN
    DEALLOCATE (obj%Key%raw)
  END IF

  IF (ALLOCATED(obj2%VALUE)) THEN
    obj%VALUE = obj2%VALUE
  ELSE IF (ALLOCATED(obj%VALUE)) THEN
    DEALLOCATE (obj%VALUE)
  END IF
END PROCEDURE Initiate13

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor1
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor1

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor2
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor2

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor3
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor3

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor4
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor4

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor5
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor5

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor6
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor6

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor7
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor7

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor8
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor8

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor9
  CALL Initiate( Ans, Key, Value )
END PROCEDURE Constructor9

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor10
  CALL  Initiate(Ans,  Key, Value )
END PROCEDURE Constructor10

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor11
  CALL  Initiate(Ans,  Key, Value )
END PROCEDURE Constructor11

!----------------------------------------------------------------------------
!                                                                 KeyValue
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor12
  CALL  Initiate(Ans,  Key, Value )
END PROCEDURE Constructor12

!----------------------------------------------------------------------------
!                                                                   Display
!----------------------------------------------------------------------------

MODULE PROCEDURE keyvalue_display
  INTEGER( I4B ) :: I
  LOGICAL(LGT) :: isInteger
  CHARACTER(:), ALLOCATABLE :: label

  I = stdout

  IF( PRESENT( UnitNo ) ) I = UnitNo

  isInteger = .FALSE.
  SELECT CASE (obj%DataType)
  CASE (REAL_RANK_0)
    label = "RealRank0"
  CASE (REAL_RANK_1)
    label = "RealRank1"
  CASE (REAL_RANK_2)
    label = "RealRank2"
  CASE (INT_RANK_0)
    label = "IntRank0"
    isInteger = .TRUE.
  CASE (INT_RANK_1)
    label = "IntRank1"
    isInteger = .TRUE.
  CASE (INT_RANK_2)
    label = "IntRank2"
    isInteger = .TRUE.
  CASE DEFAULT
    label = "Unknown"
  END SELECT

  label = label//" :: "//TRIM(obj%Key%chars())//" :: "

  IF (LEN_TRIM(msg) .NE. 0) CALL ShowValue(msg, I)

  IF (.NOT. ALLOCATED(obj%VALUE)) THEN
    CALL ShowValue(label, UnitNo=I)
  ELSE IF (isInteger) THEN
    CALL ShowValue(INT(obj%VALUE, I4B), label, UnitNo=I)
  ELSE
    CALL ShowValue(obj%VALUE, label, UnitNo=I)
  END IF
END PROCEDURE keyvalue_display

!----------------------------------------------------------------------------
!                                                                 Display
!----------------------------------------------------------------------------

MODULE PROCEDURE mp_display
  INTEGER(I4B) :: i, j

  i = stdout
  IF (PRESENT(unitno)) i = unitno

  IF (LEN_TRIM(msg) .NE. 0) CALL ShowValue(msg, i)
  CALL BlankLines(UnitNo=i)
  DO j = 1, SIZE(obj)
    CALL keyvalue_display(obj(j), "", UnitNo=i)
    CALL BlankLines(UnitNo=i)
  END DO

END PROCEDURE mp_display

!----------------------------------------------------------------------------
!                                                                      Equal
!----------------------------------------------------------------------------

MODULE PROCEDURE Equal1
  Ans = .FALSE.
  IF (.NOT. ALLOCATED(obj%Key%raw)) RETURN
  Ans = obj%Key .EQ. String(Key)
END PROCEDURE Equal1

!----------------------------------------------------------------------------
!                                                                      Equal
!----------------------------------------------------------------------------

MODULE PROCEDURE Equal2
  Ans = Equal1(obj, Key)
END PROCEDURE Equal2

!----------------------------------------------------------------------------
!                                                                      Equal
!----------------------------------------------------------------------------

MODULE PROCEDURE Equal3
  Ans = .FALSE.
  IF (.NOT. ALLOCATED(obj%Key%raw)) RETURN
  IF (.NOT. ALLOCATED(Key%raw)) RETURN
  Ans = obj%Key .EQ. Key
END PROCEDURE Equal3

!----------------------------------------------------------------------------
!                                                                      Equal
!----------------------------------------------------------------------------

MODULE PROCEDURE Equal4
  Ans = Equal3(obj, Key)
END PROCEDURE Equal4

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE keyvalue_deallocate
  obj%DataType = TypeKeyValue%DataType
  CALL obj%Key%free()
  IF (ALLOCATED(obj%VALUE)) DEALLOCATE (obj%VALUE)
END PROCEDURE keyvalue_deallocate

END SUBMODULE Constructor
