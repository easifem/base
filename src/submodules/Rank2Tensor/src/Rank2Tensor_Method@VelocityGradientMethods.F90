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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-21
! summary: Velocity gradient, strain rate and spin
!
! Ported from the old `VelocityGradient_Class`, `StrainRate_Class`
! and `ContinuumSpin_Class`.

SUBMODULE(Rank2Tensor_Method) VelocityGradientMethods
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                           VelocityGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_VelocityGradient
CALL Initiate(obj=ans, mat=mat)
END PROCEDURE obj_VelocityGradient

!----------------------------------------------------------------------------
!                                                   VelocityGradient_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_VelocityGradient_Pointer
ALLOCATE (ans)
CALL Initiate(obj=ans, mat=mat)
END PROCEDURE obj_VelocityGradient_Pointer

!----------------------------------------------------------------------------
!                                                                 StrainRate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StrainRate
ans%T = 0.5_DFP * (L%T + TRANSPOSE(L%T))
ans%isSym = .TRUE.
END PROCEDURE obj_StrainRate

!----------------------------------------------------------------------------
!                                                         StrainRate_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_StrainRate_Pointer
ALLOCATE (ans)
CALL Initiate(obj=ans, obj2=StrainRate(L))
END PROCEDURE obj_StrainRate_Pointer

!----------------------------------------------------------------------------
!                                                              ContinuumSpin
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ContinuumSpin
ans%T = 0.5_DFP * (L%T - TRANSPOSE(L%T))
ans%isSym = .FALSE.
END PROCEDURE obj_ContinuumSpin

!----------------------------------------------------------------------------
!                                                      ContinuumSpin_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ContinuumSpin_Pointer
ALLOCATE (ans)
CALL Initiate(obj=ans, obj2=ContinuumSpin(L))
END PROCEDURE obj_ContinuumSpin_Pointer

END SUBMODULE VelocityGradientMethods
