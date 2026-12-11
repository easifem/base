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

SUBMODULE(FEVariable_SubtractionMethod) Methods
USE FEVariable_GetMethod, ONLY: GetRankCase
USE FEVariable_GetMethod, ONLY: GetVarCase
USE FEVariable_GetMethod, ONLY: GetShape
USE FEVariable_GetMethod, ONLY: GetVarType
USE FEVariable_GetMethod, ONLY: GetRank
USE FEVariable_ConstructorMethod, ONLY: Initiate, ASSIGNMENT(=)
USE FEVariable_Scalar_Scalar_Subtraction, ONLY: Scalar_Scalar_Master
USE FEVariable_Scalar_Vector_Subtraction, ONLY: Scalar_Vector_Master
USE FEVariable_Scalar_Matrix_Subtraction, ONLY: Scalar_Matrix_Master
USE FEVariable_Vector_Scalar_Subtraction, ONLY: Vector_Scalar_Master
USE FEVariable_Vector_Vector_Subtraction, ONLY: Vector_Vector_Master
USE FEVariable_Matrix_Scalar_Subtraction, ONLY: Matrix_Scalar_Master
USE FEVariable_Matrix_Matrix_Subtraction, ONLY: Matrix_Matrix_Master
USE BaseType, ONLY: varopt => TypeFEVariableOpt
USE BaseType, ONLY: math => TypeMathOpt
USE InputUtility, ONLY: Input

IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                             Subtraction
!----------------------------------------------------------------------------

MODULE PROCEDURE fevar_Subtraction_1
INTEGER(I4B) :: rankCase, varCase
rankCase = GetRankCase(obj1%rank, obj2%rank)
varCase = GetVarCase(obj1%varType, obj2%varType)
CALL Subtraction_( &
  obj1=obj1, obj2=obj2, ans=ans, rankCase=rankCase, varCase=varCase)
END PROCEDURE fevar_Subtraction_1

!----------------------------------------------------------------------------
!                                                             Subtraction
!----------------------------------------------------------------------------

MODULE PROCEDURE fevar_Subtraction_2
LOGICAL(LGT) :: objOnRHS0

objOnRHS0 = Input(option=objOnRHS, default=.FALSE.)
ans%len = obj%len
ans%s = obj%s

IF (objOnRHS0) THEN
  ans%val(1:ans%len) = val - obj%val(1:ans%len)
ELSE
  ans%val(1:ans%len) = obj%val(1:ans%len) - val
END IF
END PROCEDURE fevar_Subtraction_2

!----------------------------------------------------------------------------
!                                                              Subtraction
!----------------------------------------------------------------------------

MODULE PROCEDURE fevar_Subtraction_3
SELECT CASE (rankCase)

CASE (00)
  CALL Scalar_Scalar_Master(obj1, obj2, ans, varCase)

CASE (01)
  CALL Scalar_Vector_Master(obj1, obj2, ans, varCase)

CASE (02)
  CALL Scalar_Matrix_master(obj1, obj2, ans, varCase)

CASE (10)
  CALL Vector_Scalar_master(obj1, obj2, ans, varCase)

CASE (11)
  CALL Vector_Vector_master(obj1, obj2, ans, varCase)

CASE (20)
  CALL Matrix_Scalar_master(obj1, obj2, ans, varCase)

CASE (22)
  CALL Matrix_Matrix_master(obj1, obj2, ans, varCase)

CASE DEFAULT
#ifdef DEBUG_VER
  ! the routine is PURE, so it cannot call ErrorMsg
  ERROR STOP "FEVariable Subtraction_: vector op matrix is not supported"
#endif

END SELECT
END PROCEDURE fevar_Subtraction_3

!----------------------------------------------------------------------------
!                                                             Subtraction
!----------------------------------------------------------------------------

MODULE PROCEDURE fevar_Subtraction1
INTEGER(I4B) :: rankCase, varCase, s(varopt%maxRank), tshape, &
                defineOn, vartype, rank, tsize

rankCase = GetRankCase(obj1%rank, obj2%rank)
varCase = GetVarCase(obj1%varType, obj2%varType)

CALL GetShape( &
  rankCase=rankCase, varCase=varCase, s1=obj1%s, s2=obj2%s, &
  tshape1=obj1%tshape, tshape2=obj2%tshape, ans=s, tsize=tshape)

defineOn = obj1%defineOn
vartype = GetVarType(varCase=varCase)
rank = GetRank(rankCase=rankCase)
tsize = PRODUCT(s(1:tshape))

CALL Initiate( &
  obj=ans, s=s(1:tshape), defineon=defineOn, vartype=vartype, rank=rank, &
  len=tsize)

CALL Subtraction_(obj1=obj1, obj2=obj2, ans=ans, rankCase=rankCase, &
                  varCase=varCase)
END PROCEDURE fevar_Subtraction1

!----------------------------------------------------------------------------
!                                                             Subtraction
!----------------------------------------------------------------------------

MODULE PROCEDURE fevar_Subtraction2
ans = obj
CALL Subtraction_(obj=obj, val=val, ans=ans)
END PROCEDURE fevar_Subtraction2

!----------------------------------------------------------------------------
!                                                             Subtraction
!----------------------------------------------------------------------------

MODULE PROCEDURE fevar_Subtraction3
ans = obj
CALL Subtraction_(obj=obj, val=val, ans=ans, objOnRHS=math%yes)
END PROCEDURE fevar_Subtraction3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods

