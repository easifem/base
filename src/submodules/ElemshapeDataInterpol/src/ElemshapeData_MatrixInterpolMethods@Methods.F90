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

SUBMODULE(ElemshapeData_MatrixInterpolMethods) Methods
USE BaseType, ONLY: TypeFEVariableConstant
USE BaseType, ONLY: TypeFEVariableMatrix
USE BaseType, ONLY: TypeFEVariableOpt
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableSpaceTime
USE BaseType, ONLY: math => TypeMathOpt
USE FEVariable_Method, ONLY: FEVariableGetInterpolation_ => GetInterpolation_
USE FEVariable_Method, ONLY: FEVariableSize => Size
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                           getinterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation1
INTEGER(I4B) :: dim1, dim2, dim3

dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = obj%nips
CALL Reallocate(ans, dim1, dim2, dim3)
CALL GetInterpolation_(obj=obj, val=val, ans=ans, dim1=dim1, dim2=dim2, &
                       dim3=dim3, scale=math%one, addContribution=math%no)
END PROCEDURE obj_GetInterpolation1

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_1
dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = obj%nips
CALL GetInterpolation_(obj=obj, val=val, ans=ans, dim1=dim1, dim2=dim2, &
                       dim3=dim3, scale=math%one, addContribution=math%no)
END PROCEDURE obj_GetInterpolation_1

!----------------------------------------------------------------------------
!                                                          GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_2
INTEGER(I4B) :: ips, ii, valNNS, minNNS

dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = obj%nips

IF (.NOT. addContribution) ans(1:dim1, 1:dim2, 1:dim3) = 0.0_DFP

valNNS = SIZE(val, 3)
minNNS = MIN(valNNS, obj%nns)

DO ips = 1, dim3
  DO ii = 1, minNNS
    ans(1:dim1, 1:dim2, ips) = ans(1:dim1, 1:dim2, ips) + &
                               scale * val(1:dim1, 1:dim2, ii) * &
                               obj%N(ii, ips)
  END DO
END DO
END PROCEDURE obj_GetInterpolation_2

!----------------------------------------------------------------------------
!                                                         getSTinterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation2
INTEGER(I4B) :: dim1, dim2, dim3

dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = obj%nips
CALL Reallocate(ans, dim1, dim2, dim3)
CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, dim2=dim2, &
                       dim3=dim3, scale=math%one, addContribution=math%no)
END PROCEDURE obj_GetInterpolation2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_3
dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = obj%nips
CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, dim2=dim2, &
                       dim3=dim3, scale=math%one, addContribution=math%no)
END PROCEDURE obj_GetInterpolation_3

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_4
INTEGER(I4B) :: minNNT, valNNT, aa
REAL(DFP) :: myscale

dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = obj%nips

valNNT = SIZE(val, 4)
minNNT = MIN(valNNT, obj%nnt)

IF (.NOT. addContribution) ans(1:dim1, 1:dim2, 1:dim3) = 0.0_DFP

DO aa = 1, minNNT
  myscale = obj%T(aa) * scale
  CALL GetInterpolation_(obj=obj, ans=ans, val=val(:, :, :, aa), &
                         dim1=dim1, dim2=dim2, dim3=dim3, scale=myscale, &
                         addContribution=math%yes)
END DO
END PROCEDURE obj_GetInterpolation_4

!----------------------------------------------------------------------------
!                                                         getSTinterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation3
INTEGER(I4B) :: dim1, dim2, dim3, dim4

dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = 0
dim4 = SIZE(obj)
IF (dim4 .GT. 0) dim3 = obj(1)%nips

CALL Reallocate(ans, dim1, dim2, dim3, dim4)
CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, dim2=dim2, &
                       dim3=dim3, dim4=dim4, scale=math%one, &
                       addContribution=math%no)
END PROCEDURE obj_GetInterpolation3

!----------------------------------------------------------------------------
!                                                            GetInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_5
dim1 = SIZE(val, 1)
dim2 = SIZE(val, 2)
dim3 = 0
dim4 = SIZE(obj)
IF (dim4 .GT. 0) dim3 = obj(1)%nips

CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, dim2=dim2, &
                       dim3=dim3, dim4=dim4, scale=math%one, &
                       addContribution=math%no)
END PROCEDURE obj_GetInterpolation_5

!----------------------------------------------------------------------------
!                                                       obj_GetInterpolation_6
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_6
INTEGER(I4B) :: ipt

dim1 = 0
dim2 = 0
dim3 = 0
dim4 = SIZE(obj)

DO ipt = 1, dim4
  CALL GetInterpolation_(obj=obj(ipt), ans=ans(:, :, :, ipt), &
                         val=val, dim1=dim1, dim2=dim2, dim3=dim3, &
                         scale=scale, addContribution=addContribution)
END DO
END PROCEDURE obj_GetInterpolation_6

!----------------------------------------------------------------------------
!                                                           getinterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation4
INTEGER(I4B) :: dim1, dim2, dim3

dim1 = FEVariableSize(val, 1)
dim2 = FEVariableSize(val, 2)
dim3 = obj%nips

CALL Reallocate(ans, dim1, dim2, dim3)
CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, dim2=dim2, &
                       dim3=dim3, scale=math%one, addContribution=math%no)
IF (dim1 .EQ. 0 .AND. dim2 .EQ. 0 .AND. dim3 .EQ. 0) THEN
  CALL Reallocate(ans, 0, 0, 0)
END IF
END PROCEDURE obj_GetInterpolation4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_7
CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, dim2=dim2, &
                       dim3=dim3, scale=math%one, addContribution=math%no)
END PROCEDURE obj_GetInterpolation_7

!----------------------------------------------------------------------------
!                                                       obj_GetInterpolation_8
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_8
INTEGER(I4B) :: timeIndx0

dim1 = 0
dim2 = 0
dim3 = 0
timeIndx0 = 1_I4B
IF (PRESENT(timeIndx)) timeIndx0 = timeIndx

SELECT CASE (val%vartype)
CASE (TypeFEVariableOpt%constant)
  CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableMatrix, &
                                   vartype=TypeFEVariableConstant, &
                                   N=obj%N, nns=obj%nns, nips=obj%nips, &
                                   scale=scale, &
                                   addContribution=addContribution, &
                                   ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)

CASE (TypeFEVariableOpt%space)
  CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableMatrix, &
                                   vartype=TypeFEVariableSpace, &
                                   N=obj%N, nns=obj%nns, nips=obj%nips, &
                                   scale=scale, &
                                   addContribution=addContribution, &
                                   ans=ans, dim1=dim1, dim2=dim2, dim3=dim3)

CASE (TypeFEVariableOpt%spacetime)
  SELECT TYPE (obj)
  TYPE IS (STElemShapeData_)
    CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableMatrix, &
                                     vartype=TypeFEVariableSpaceTime, &
                                     N=obj%N, nns=obj%nns, nips=obj%nips, &
                                     T=obj%T, nnt=obj%nnt, &
                                     scale=scale, &
                                     addContribution=addContribution, &
                                     ans=ans, dim1=dim1, dim2=dim2, &
                                     dim3=dim3, timeIndx=timeIndx0)

  END SELECT
END SELECT
END PROCEDURE obj_GetInterpolation_8

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_9
nrow = 0
ncol = 0
SELECT CASE (val%vartype)
CASE (TypeFEVariableOpt%constant)
  CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableMatrix, &
                                   vartype=TypeFEVariableConstant, &
                                   N=obj%N, nns=obj%nns, &
                                   spaceIndx=spaceIndx, &
                                   timeIndx=timeIndx, &
                                   scale=scale, &
                                   addContribution=addContribution, &
                                   ans=ans, nrow=nrow, ncol=ncol)

CASE (TypeFEVariableOpt%space)
  CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableMatrix, &
                                   vartype=TypeFEVariableSpace, &
                                   N=obj%N, nns=obj%nns, &
                                   spaceIndx=spaceIndx, &
                                   timeIndx=timeIndx, &
                                   scale=scale, &
                                   addContribution=addContribution, &
                                   ans=ans, nrow=nrow, ncol=ncol)

CASE (TypeFEVariableOpt%spacetime)
  SELECT TYPE (obj)
  TYPE IS (STElemShapeData_)
    CALL FEVariableGetInterpolation_(obj=val, &
                                     RANK=TypeFEVariableMatrix, &
                                     vartype=TypeFEVariableSpaceTime, &
                                     N=obj%N, nns=obj%nns, &
                                     spaceIndx=spaceIndx, &
                                     timeIndx=timeIndx, &
                                     T=obj%T, nnt=obj%nnt, &
                                     scale=scale, &
                                     addContribution=addContribution, &
                                     ans=ans, nrow=nrow, ncol=ncol)
  END SELECT
END SELECT
END PROCEDURE obj_GetInterpolation_9

!----------------------------------------------------------------------------
!                                                           getinterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation5
INTEGER(I4B) :: dim1, dim2, dim3, dim4

dim1 = FEVariableSIZE(val, 1)
dim2 = FEVariableSIZE(val, 2)
dim3 = 0
dim4 = SIZE(obj)
IF (dim4 .GT. 0) dim3 = obj(1)%nips

CALL Reallocate(ans, dim1, dim2, dim3, dim4)
CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, &
                       dim2=dim2, dim3=dim3, dim4=dim4, scale=math%one, &
                       addContribution=math%no)
IF (dim4 .GT. 0 .AND. dim1 .EQ. 0 .AND. dim2 .EQ. 0 &
    .AND. dim3 .EQ. 0) THEN
  CALL Reallocate(ans, 0, 0, 0, dim4)
END IF
END PROCEDURE obj_GetInterpolation5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_10
CALL GetInterpolation_(obj=obj, ans=ans, val=val, dim1=dim1, &
                       dim2=dim2, dim3=dim3, dim4=dim4, scale=math%one, &
                       addContribution=math%no)
END PROCEDURE obj_GetInterpolation_10

!----------------------------------------------------------------------------
!                                                      obj_GetInterpolation_11
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_11
INTEGER(I4B) :: ipt

dim1 = 0
dim2 = 0
dim3 = 0
dim4 = SIZE(obj)
DO ipt = 1, dim4
  CALL GetInterpolation_(obj=obj(ipt), ans=ans(:, :, :, ipt), &
                         val=val, dim1=dim1, dim2=dim2, &
                         dim3=dim3, scale=scale, &
                         addContribution=addContribution, &
                         timeIndx=ipt)
END DO
END PROCEDURE obj_GetInterpolation_11

!----------------------------------------------------------------------------
!                                                      interpolationOfVector
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Interpolation1
CALL GetInterpolation(obj=obj, val=val, ans=ans)
END PROCEDURE obj_Interpolation1

!----------------------------------------------------------------------------
!                                                            STinterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_STInterpolation1
CALL GetInterpolation(obj=obj, val=val, ans=ans)
END PROCEDURE obj_STInterpolation1

END SUBMODULE Methods
