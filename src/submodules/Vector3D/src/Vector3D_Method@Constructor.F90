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
! date: 2021-02-24
! summary: Constructor methods of [[Vector3D_]]

SUBMODULE(Vector3D_Method) Constructor
USE Display_Method, ONLY: RealDisplay => Display
USE InputUtility, ONLY: Input

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                     SHAPE
!----------------------------------------------------------------------------

MODULE PROCEDURE get_shape
Ans = 3_I4B
END PROCEDURE get_shape

!----------------------------------------------------------------------------
!                                                                      SIZE
!----------------------------------------------------------------------------

MODULE PROCEDURE get_size
#ifdef DEBUG_VER
IF (PRESENT(Dims)) THEN
  IF (Dims .NE. 1_I4B) THEN
    ERROR STOP "[ARG ERROR] :: get_size - Dims must be 1"
  END IF
END IF
#endif

Ans = 3_I4B
END PROCEDURE get_size

!----------------------------------------------------------------------------
!                                                         getTotalDimension
!----------------------------------------------------------------------------

MODULE PROCEDURE Vec3D_getTotalDimension
ans = obj%tDimension
END PROCEDURE Vec3D_getTotalDimension

!----------------------------------------------------------------------------
!                                                        setTotalDimension
!----------------------------------------------------------------------------

MODULE PROCEDURE Vec3D_setTotalDimension
obj%tDimension = tDimension
END PROCEDURE Vec3D_setTotalDimension

!----------------------------------------------------------------------------
!                                                                   ALLOCATE
!----------------------------------------------------------------------------

MODULE PROCEDURE Allocate_Data
obj%val = 0.0_DFP
CALL setTotalDimension(obj, 1_I4B)
END PROCEDURE Allocate_Data

!----------------------------------------------------------------------------
!                                                                 DEALLOCATE
!----------------------------------------------------------------------------

MODULE PROCEDURE Deallocate_Data
obj%val = 0.0_DFP
CALL setTotalDimension(obj, 1_I4B)
END PROCEDURE Deallocate_Data

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE initiate_obj_from_val
INTEGER(I4B) :: n

n = MIN(SIZE(Val), 3)
obj%val(1:n) = Val(1:n)
obj%val(n + 1:3) = 0.0_DFP
CALL setTotalDimension(obj, 1_I4B)
END PROCEDURE initiate_obj_from_val

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE initiate_obj_from_obj
obj%val = Anotherobj%val
obj%tDimension = Anotherobj%tDimension
END PROCEDURE initiate_obj_from_obj

!----------------------------------------------------------------------------
!                                                                  Vector3D
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor1
Ans = Val
END PROCEDURE Constructor1

!----------------------------------------------------------------------------
!                                                         Vector3D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor_1
ALLOCATE (Ans)
CALL Initiate(obj=Ans, Val=Val)
END PROCEDURE Constructor_1

!----------------------------------------------------------------------------
!                                                           Vector3D_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Constructor_2
ALLOCATE (Ans)
CALL Initiate(obj=Ans, Anotherobj=obj)
END PROCEDURE Constructor_2

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE Display_obj
INTEGER(I4B) :: i

i = Input(default=stdout, option=UnitNo)
CALL RealDisplay(val=obj%val, msg=Msg, unitNo=i)
END PROCEDURE Display_obj

END SUBMODULE Constructor
