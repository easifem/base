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

SUBMODULE(PushPopUtility) Methods
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Push1
#include "./PushPop/Push_Scalar.inc"
END PROCEDURE Push1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Push2
#include "./PushPop/Push_Scalar.inc"
END PROCEDURE Push2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Push3
#include "./PushPop/Push_Scalar.inc"
END PROCEDURE Push3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Push4
#include "./PushPop/Push_Scalar.inc"
END PROCEDURE Push4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Push5
#include "./PushPop/Push_Scalar.inc"
END PROCEDURE Push5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Push6
#include "./PushPop/Push_Scalar.inc"
END PROCEDURE Push6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Pop1
#include "./PushPop/Pop_Scalar.inc"
END PROCEDURE Pop1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Pop2
#include "./PushPop/Pop_Scalar.inc"
END PROCEDURE Pop2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Pop3
#include "./PushPop/Pop_Scalar.inc"
END PROCEDURE Pop3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Pop4
#include "./PushPop/Pop_Scalar.inc"
END PROCEDURE Pop4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Pop5
#include "./PushPop/Pop_Scalar.inc"
END PROCEDURE Pop5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE Pop6
#include "./PushPop/Pop_Scalar.inc"
END PROCEDURE Pop6

END SUBMODULE Methods
