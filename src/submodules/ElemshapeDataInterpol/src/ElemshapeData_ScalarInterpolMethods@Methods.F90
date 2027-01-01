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

SUBMODULE(ElemshapeData_ScalarInterpolMethods) Methods
USE BaseType, ONLY: TypeFEVariableConstant, TypeFEVariableOpt, &
                    TypeFEVariableScalar, TypeFEVariableSpace, &
                    TypeFEVariableSpaceTime
USE FEVariable_Method, ONLY: FEVariableGetInterpolation_ => GetInterpolation_
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                            GetInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation1
INTEGER(I4B) :: tsize
CALL Reallocate(ans, obj%nips)
CALL GetInterpolation_(obj=obj, ans=ans, val=val, &
                       tsize=tsize, scale=1.0_DFP, addContribution=.FALSE.)
END PROCEDURE obj_GetInterpolation1

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_1
CALL GetInterpolation_(obj=obj, ans=ans, val=val, &
                       tsize=tsize, scale=1.0_DFP, addContribution=.FALSE.)
END PROCEDURE obj_GetInterpolation_1

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_2
INTEGER(I4B) :: minNNS, valNNS, ips, ii

tsize = obj%nips
valNNS = SIZE(val)
minNNS = MIN(valNNS, obj%nns)

IF (.NOT. addContribution) ans(1:tsize) = 0.0_DFP

!ans(1:obj%nips) = MATMUL(val(1:minNNS), obj%N(1:minNNS, 1:obj%nips))
DO ips = 1, obj%nips
  DO ii = 1, minNNS
    ans(ips) = ans(ips) + scale * val(ii) * obj%N(ii, ips)
  END DO
END DO
END PROCEDURE obj_GetInterpolation_2

!----------------------------------------------------------------------------
!                                                            GetInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation2
INTEGER(I4B) :: tsize
CALL Reallocate(ans, obj%nips)
CALL GetInterpolation_(obj=obj, ans=ans, val=val, &
                       tsize=tsize, scale=1.0_DFP, addContribution=.FALSE.)
END PROCEDURE obj_GetInterpolation2

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_3
CALL GetInterpolation_(obj=obj, ans=ans, val=val, &
                       tsize=tsize, scale=1.0_DFP, addContribution=.FALSE.)
END PROCEDURE obj_GetInterpolation_3

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_4
INTEGER(I4B) :: minNNT, valNNT, aa
REAL(DFP) :: myscale

tsize = obj%nips
valNNT = SIZE(val, 2)
minNNT = MIN(valNNT, obj%nnt)

IF (.NOT. addContribution) ans(1:obj%nips) = 0.0_DFP

DO aa = 1, minNNT
  myscale = obj%T(aa) * scale
  CALL GetInterpolation_(obj=obj, ans=ans, val=val(:, aa), &
                         tsize=tsize, scale=myscale, addContribution=.TRUE.)
END DO
END PROCEDURE obj_GetInterpolation_4

!----------------------------------------------------------------------------
!                                                            GetInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation3
INTEGER(I4B) :: nrow, ncol

nrow = 0
ncol = SIZE(obj)
IF (ncol .GT. 0) nrow = obj(1)%nips
CALL Reallocate(ans, nrow, ncol)
CALL GetInterpolation_(obj=obj, ans=ans, &
                       val=val, nrow=nrow, ncol=ncol, scale=1.0_DFP, &
                       addContribution=.FALSE.)
END PROCEDURE obj_GetInterpolation3

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_5
CALL GetInterpolation_(obj=obj, ans=ans, &
                       val=val, nrow=nrow, ncol=ncol, scale=1.0_DFP, &
                       addContribution=.FALSE.)
END PROCEDURE obj_GetInterpolation_5

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_6
INTEGER(I4B) :: ipt

nrow = 0 !! We will read nrow in the loop below
ncol = SIZE(obj)

DO ipt = 1, ncol
  CALL GetInterpolation_(obj=obj(ipt), ans=ans(:, ipt), &
                         val=val, tsize=nrow, scale=scale, &
                         addContribution=addContribution)
END DO
END PROCEDURE obj_GetInterpolation_6

!----------------------------------------------------------------------------
!                                                            GetInterpolation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation4
INTEGER(I4B) :: tsize
CALL Reallocate(ans, obj%nips)
CALL GetInterpolation_(obj=obj, ans=ans, val=val, tsize=tsize)
IF (tsize .EQ. 0) CALL Reallocate(ans, 0)
END PROCEDURE obj_GetInterpolation4

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_7
REAL(DFP), PARAMETER :: one = 1.0_DFP
LOGICAL(LGT), PARAMETER :: no = .FALSE.
CALL GetInterpolation_(obj=obj, ans=ans, val=val, tsize=tsize, &
                       scale=one, addContribution=no)
END PROCEDURE obj_GetInterpolation_7

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetInterpolation_8
INTEGER(I4B) :: timeIndx0

tsize = 0
timeIndx0 = 1_I4B
IF (PRESENT(timeIndx)) timeIndx0 = timeIndx

SELECT CASE (val%vartype)
CASE (TypeFEVariableOpt%constant)
  CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableScalar, &
                                   vartype=TypeFEVariableConstant, &
                                   N=obj%N, nns=obj%nns, nips=obj%nips, &
                                   scale=scale, &
                                   addContribution=addContribution, &
                                   ans=ans, tsize=tsize)

CASE (TypeFEVariableOpt%space)
  CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableScalar, &
                                   vartype=TypeFEVariableSpace, &
                                   N=obj%N, nns=obj%nns, nips=obj%nips, &
                                   scale=scale, &
                                   addContribution=addContribution, &
                                   ans=ans, tsize=tsize)

CASE (TypeFEVariableOpt%spacetime)
  SELECT TYPE (obj); TYPE IS (STElemShapeData_)
      CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableScalar, &
                                       vartype=TypeFEVariableSpaceTime, &
                                       N=obj%N, nns=obj%nns, nips=obj%nips, &
                                       T=obj%T, nnt=obj%nnt, &
                                       scale=scale, &
                                       addContribution=addContribution, &
                                       ans=ans, tsize=tsize, &
                                       timeIndx=timeIndx0)

      END SELECT

      END SELECT
      END PROCEDURE obj_GetInterpolation_8

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

      MODULE PROCEDURE obj_GetInterpolation_9
      SELECT CASE (val%vartype)
      CASE (TypeFEVariableOpt%constant)
        CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableScalar, &
                                         vartype=TypeFEVariableConstant, &
                                         N=obj%N, nns=obj%nns, &
                                         spaceIndx=spaceIndx, &
                                         timeIndx=timeIndx, &
                                         scale=scale, &
                                         addContribution=addContribution, &
                                         ans=ans)

      CASE (TypeFEVariableOpt%space)
        CALL FEVariableGetInterpolation_(obj=val, RANK=TypeFEVariableScalar, &
                                         vartype=TypeFEVariableSpace, &
                                         N=obj%N, nns=obj%nns, &
                                         spaceIndx=spaceIndx, &
                                         timeIndx=timeIndx, &
                                         scale=scale, &
                                         addContribution=addContribution, &
                                         ans=ans)

      CASE (TypeFEVariableOpt%spaceTime)
        SELECT TYPE (obj); TYPE IS (STElemShapeData_)
            CALL FEVariableGetInterpolation_(obj=val, &
                                             RANK=TypeFEVariableScalar, &
                                             vartype=TypeFEVariableSpaceTime, &
                                             N=obj%N, nns=obj%nns, &
                                             spaceIndx=spaceIndx, &
                                             timeIndx=timeIndx, &
                                             T=obj%T, nnt=obj%nnt, &
                                             scale=scale, &
                                             addContribution=addContribution, &
                                             ans=ans)

            END SELECT
            END SELECT
            END PROCEDURE obj_GetInterpolation_9

!----------------------------------------------------------------------------
!                                                            GetInterpolation
!----------------------------------------------------------------------------

            MODULE PROCEDURE obj_GetInterpolation5
            INTEGER(I4B) :: nrow, ncol
            REAL(DFP), PARAMETER :: one = 1.0_DFP
            LOGICAL(LGT), PARAMETER :: no = .FALSE.

            nrow = 0
            ncol = SIZE(obj)
            IF (ncol .GT. 0) nrow = obj(1)%nips
            CALL Reallocate(ans, nrow, ncol)
            CALL GetInterpolation_(obj=obj, ans=ans, val=val, nrow=nrow, &
                                   ncol=ncol, scale=one, addContribution=no)
            IF (ncol .GT. 0 .AND. nrow .EQ. 0) THEN
              CALL Reallocate(ans, 0, ncol)
            END IF
            END PROCEDURE obj_GetInterpolation5

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

            MODULE PROCEDURE obj_GetInterpolation_10
            REAL(DFP), PARAMETER :: one = 1.0_DFP
            LOGICAL(LGT), PARAMETER :: no = .FALSE.

            CALL GetInterpolation_(obj=obj, ans=ans, val=val, nrow=nrow, &
                                   ncol=ncol, scale=one, addContribution=no)
            END PROCEDURE obj_GetInterpolation_10

!----------------------------------------------------------------------------
!                                                           GetInterpolation_
!----------------------------------------------------------------------------

            MODULE PROCEDURE obj_GetInterpolation_11
            INTEGER(I4B) :: ipt

            nrow = 0
            ncol = SIZE(obj)

            DO ipt = 1, ncol
              CALL GetInterpolation_(obj=obj(ipt), ans=ans(:, ipt), &
                                     val=val, tsize=nrow, scale=scale, &
                                     addContribution=addContribution, &
                                     timeIndx=ipt)
            END DO
            END PROCEDURE obj_GetInterpolation_11

!----------------------------------------------------------------------------
!                                                               Interpolation
!----------------------------------------------------------------------------

            MODULE PROCEDURE obj_Interpolation1
            CALL GetInterpolation(obj=obj, ans=ans, val=val)
            END PROCEDURE obj_Interpolation1

!----------------------------------------------------------------------------
!                                                             STInterpolation
!----------------------------------------------------------------------------

            MODULE PROCEDURE obj_STInterpolation1
            CALL GetInterpolation(obj=obj, ans=ans, val=val)
            END PROCEDURE obj_STInterpolation1

            END SUBMODULE Methods
