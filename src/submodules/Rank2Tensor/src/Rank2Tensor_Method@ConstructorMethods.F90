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
! date: 2021-03-17
! summary: Constructors and assignment of [[Rank2Tensor_]]

SUBMODULE(Rank2Tensor_Method) ConstructorMethods
USE GlobalData, ONLY: Eye3
USE GlobalData, ONLY: StressTypeVoigt
USE InputUtility, ONLY: Input
USE InvUtility, ONLY: Util_Inv => Inv
USE VoigtRank2Tensor_Method, ONLY: VoigtRank2Tensor_Initiate => Initiate
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
obj%T = obj2%T
obj%isSym = obj2%isSym

! Keep the stress measure when a Stress_ is copied into a Stress_
SELECT TYPE (obj)
CLASS IS (Stress_)
  SELECT TYPE (obj2)
  CLASS IS (Stress_)
    obj%stressType = obj2%stressType
  END SELECT
END SELECT
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
obj%T = mat
obj%isSym = Input(option=isSym, default=.FALSE.)
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate3
obj%T(1, 1) = V%V(1)
obj%T(2, 2) = V%V(2)
obj%T(3, 3) = V%V(3)
obj%T(1, 2) = V%scale * V%V(4)
obj%T(2, 1) = obj%T(1, 2)
obj%T(2, 3) = V%scale * V%V(5)
obj%T(3, 2) = obj%T(2, 3)
obj%T(1, 3) = V%scale * V%V(6)
obj%T(3, 1) = obj%T(1, 3)
obj%isSym = .TRUE.
END PROCEDURE obj_Initiate3

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate4
CALL VoigtRank2Tensor_Initiate(obj=obj, T=T%T, voigtType=voigtType)
END PROCEDURE obj_Initiate4

!----------------------------------------------------------------------------
!                                                                Rank2Tensor
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Rank2Tensor1
CALL Initiate(obj=ans, mat=mat, isSym=isSym)
END PROCEDURE obj_Rank2Tensor1

!----------------------------------------------------------------------------
!                                                                Rank2Tensor
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Rank2Tensor2
CALL Initiate(obj=ans, V=V)
END PROCEDURE obj_Rank2Tensor2

!----------------------------------------------------------------------------
!                                                        Rank2Tensor_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Rank2Tensor_Pointer1
ALLOCATE (ans)
CALL Initiate(obj=ans, mat=mat, isSym=isSym)
END PROCEDURE obj_Rank2Tensor_Pointer1

!----------------------------------------------------------------------------
!                                                        Rank2Tensor_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Rank2Tensor_Pointer2
ALLOCATE (ans)
CALL Initiate(obj=ans, V=V)
END PROCEDURE obj_Rank2Tensor_Pointer2

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Assign1
CALL Initiate(obj=obj, mat=mat)
END PROCEDURE obj_Assign1

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Assign2
mat = obj%T
END PROCEDURE obj_Assign2

!----------------------------------------------------------------------------
!                                                                 Assignment
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Assign3
CALL VoigtRank2Tensor_Initiate(obj=V, T=obj%T, &
                               voigtType=StressTypeVoigt)
END PROCEDURE obj_Assign3

!----------------------------------------------------------------------------
!                                                             IdentityTensor
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IdentityTensor
CALL Initiate(obj=obj, mat=Eye3, isSym=.TRUE.)
END PROCEDURE obj_IdentityTensor

!----------------------------------------------------------------------------
!                                                                    getOnes
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetOnes
obj%T = 1.0_DFP
obj%isSym = .TRUE.
END PROCEDURE obj_GetOnes

!----------------------------------------------------------------------------
!                                                                   getZeros
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetZeros
obj%T = 0.0_DFP
obj%isSym = .TRUE.
END PROCEDURE obj_GetZeros

!----------------------------------------------------------------------------
!                                                            IsotropicTensor
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsotropicTensor
CALL Initiate(obj=obj, mat=lambda * Eye3, isSym=.TRUE.)
END PROCEDURE obj_IsotropicTensor

!----------------------------------------------------------------------------
!                                                                      isSym
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsSym
ans = obj%isSym
END PROCEDURE obj_IsSym

!----------------------------------------------------------------------------
!                                                               isDeviatoric
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_IsDeviatoric
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: tr

tr = obj%T(1, 1) + obj%T(2, 2) + obj%T(3, 3)
ans = ABS(tr) .LE. tol * MAXVAL(ABS(obj%T))
END PROCEDURE obj_IsDeviatoric

!----------------------------------------------------------------------------
!                                                                        Inv
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Inv
CALL Util_Inv(invA=invObj%T, A=obj%T)
invObj%isSym = obj%isSym
END PROCEDURE obj_Inv

!----------------------------------------------------------------------------
!                                                                  Transpose
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_TRANSPOSE
ans%T = TRANSPOSE(obj%T)
ans%isSym = obj%isSym
END PROCEDURE obj_TRANSPOSE

!----------------------------------------------------------------------------
!                                                                        Sym
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Sym
IF (obj%isSym) THEN
  ans%T = obj%T
ELSE
  ans%T = 0.5_DFP * (obj%T + TRANSPOSE(obj%T))
END IF
ans%isSym = .TRUE.
END PROCEDURE obj_Sym

!----------------------------------------------------------------------------
!                                                                    SkewSym
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SkewSym
ans%T = 0.5_DFP * (obj%T - TRANSPOSE(obj%T))
ans%isSym = .FALSE.
END PROCEDURE obj_SkewSym

END SUBMODULE ConstructorMethods
