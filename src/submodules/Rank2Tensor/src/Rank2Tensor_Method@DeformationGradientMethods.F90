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
! summary: Methods for [[DeformationGradient_]]
!
! Ported from the old `DeformationGradient_Class` (`Constructor`,
! `Components`: `.J.`, `.U.`, `.V.`, `.R.`, `.EigenValues.`).

SUBMODULE(Rank2Tensor_Method) DeformationGradientMethods
USE EigenUtility, ONLY: SymEigenValues3by3
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                        DeformationGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DeformationGradient1
IF (PRESENT(obj)) THEN
  CALL Initiate(obj=ans, obj2=obj)
ELSE
  CALL IdentityTensor(obj=ans)
END IF
END PROCEDURE obj_DeformationGradient1

!----------------------------------------------------------------------------
!                                                        DeformationGradient
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DeformationGradient2
CALL Initiate(obj=ans, mat=mat)
END PROCEDURE obj_DeformationGradient2

!----------------------------------------------------------------------------
!                                                DeformationGradient_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DeformationGradient_Pointer1
ALLOCATE (ans)
IF (PRESENT(obj)) THEN
  CALL Initiate(obj=ans, obj2=obj)
ELSE
  CALL IdentityTensor(obj=ans)
END IF
END PROCEDURE obj_DeformationGradient_Pointer1

!----------------------------------------------------------------------------
!                                                DeformationGradient_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_DeformationGradient_Pointer2
ALLOCATE (ans)
CALL Initiate(obj=ans, mat=mat)
END PROCEDURE obj_DeformationGradient_Pointer2

!----------------------------------------------------------------------------
!                                                                   Jacobian
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Jacobian
ans = Det(F)
END PROCEDURE obj_Jacobian

!----------------------------------------------------------------------------
!                                                               RightStretch
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_RightStretch
TYPE(Rank2Tensor_) :: R, V

CALL PolarDecomp(obj=F, R=R, U=ans, V=V)
END PROCEDURE obj_RightStretch

!----------------------------------------------------------------------------
!                                                                LeftStretch
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_LeftStretch
TYPE(Rank2Tensor_) :: R, U

CALL PolarDecomp(obj=F, R=R, U=U, V=ans)
END PROCEDURE obj_LeftStretch

!----------------------------------------------------------------------------
!                                                                   Rotation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Rotation
TYPE(Rank2Tensor_) :: U, V

CALL PolarDecomp(obj=F, R=ans, U=U, V=V)
END PROCEDURE obj_Rotation

!----------------------------------------------------------------------------
!                                                           PrincipalStretch
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_PrincipalStretch
REAL(DFP) :: eigenValues(3)

! the eigenvalues come in increasing order
eigenValues = SymEigenValues3by3(MATMUL(TRANSPOSE(F%T), F%T))
ans = SQRT(MAX(eigenValues(3:1:-1), 0.0_DFP))
END PROCEDURE obj_PrincipalStretch

END SUBMODULE DeformationGradientMethods
