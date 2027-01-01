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

SUBMODULE(ElemshapeData_HRGNParamMethods) Methods
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableSpaceTime
USE BaseType, ONLY: TypeFEVariableVector
USE ElemshapeData_HminHmaxMethods, ONLY: GetHminHmax
USE ElemshapeData_ProjectionMethods, ONLY: GetProjectionOfdNdXt
USE ElemshapeData_ProjectionMethods, ONLY: GetProjectionOfdNTdXt
USE ElemshapeData_UnitNormalMethods, ONLY: GetUnitNormal
USE FEVariable_ConstructorMethod, ONLY: DEALLOCATE
USE FEVariable_QuadratureVariableMethod, ONLY: QuadratureVariable
USE GlobalData, ONLY: zero
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                               getHRGNParam
!----------------------------------------------------------------------------

PURE SUBROUTINE obj_GetHRGNParamSpaceHelper(obj, h, val, opt)
  CLASS(ElemshapeData_), INTENT(IN) :: obj
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: h(:)
  TYPE(FEVariable_), INTENT(IN) :: val
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt

  !! define internal variables

  INTEGER(I4B) :: ii
  REAL(DFP) :: areal
  REAL(DFP), ALLOCATABLE :: q(:, :), hmin(:), hmax(:)
  !! rdNdXt; (I,ips) => projection of dNdXt on unit normal
  TYPE(FEVariable_) :: rvar
  !! vector variable for keeping r

  !! Main

  !! The arrays of obj can be larger than the stored data, so take the
  !! sizes from obj and not from the arrays.

  CALL Reallocate(h, obj%nips)

  !! Get unitNormal in q

  CALL GetUnitNormal(obj=obj, val=val, r=q)

  !! GetUnitNormal leaves q unallocated for a val that is neither a
  !! scalar nor a vector. Then there is no direction: q = 0, h = hmin.

  IF (.NOT. ALLOCATED(q)) THEN
    CALL Reallocate(q, obj%nsd, obj%nips)
    q = 0.0_DFP
  END IF

  !! Convert unit normal to [[FEVariable_]]

  rvar = QuadratureVariable(q, TypeFEVariableVector, TypeFEVariableSpace)

  !! Call get projection of dNdXt in q

  CALL GetProjectionOfdNdXt(obj=obj, ans=q, c=rvar, &
                            crank=TypeFEVariableVector)

  !! Calculate hmin and hmax

  CALL GetHminHmax(obj=obj, hmax=hmax, hmin=hmin)

  DO ii = 1, SIZE(h)
    areal = SUM(ABS(q(:, ii)))
    !! zero direction: areal is zero up to round-off
    IF (areal .LE. zero) THEN
      h(ii) = hmin(ii)
    ELSE
      h(ii) = 2.0_DFP / areal
    END IF
  END DO

  IF (ALLOCATED(q)) DEALLOCATE (q)
  IF (ALLOCATED(hmin)) DEALLOCATE (hmin)
  IF (ALLOCATED(hmax)) DEALLOCATE (hmax)
  CALL DEALLOCATE (rvar)
END SUBROUTINE obj_GetHRGNParamSpaceHelper

!----------------------------------------------------------------------------
!                                                              getHRGNParam
!----------------------------------------------------------------------------

PURE SUBROUTINE obj_GetHRGNParamSpaceTimeHelper(obj, h, val, opt)
  CLASS(STElemshapeData_), INTENT(IN) :: obj
  REAL(DFP), ALLOCATABLE, INTENT(INOUT) :: h(:)
  TYPE(FEVariable_), INTENT(IN) :: val
  INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt

  !! internal variables

  INTEGER(I4B) :: ii
  REAL(DFP) :: areal
  REAL(DFP), ALLOCATABLE :: r(:, :), hmin(:), hmax(:)
  REAL(DFP), ALLOCATABLE :: q(:, :, :)
  !! rdNTdXt; (I,a,ips)m => projection of dNTdXt on unit normal
  TYPE(FEVariable_) :: rvar

  !! main

  !! The arrays of obj can be larger than the stored data, so take the
  !! sizes from obj and not from the arrays.

  CALL Reallocate(h, obj%nips)

  !! Get unitNormal in r

  CALL GetUnitNormal(obj=obj, val=val, r=r)

  !! GetUnitNormal leaves r unallocated for a val that is neither a
  !! scalar nor a vector. Then there is no direction: r = 0, h = hmin.

  IF (.NOT. ALLOCATED(r)) THEN
    CALL Reallocate(r, obj%nsd, obj%nips)
    r = 0.0_DFP
  END IF

  !! Make [[FEVariable_]]

  rvar = QuadratureVariable(r, TypeFEVariableVector, TypeFEVariableSpace)

  !! Get Projection of dNTdXt in q

  CALL GetProjectionOfdNTdXt(obj=obj, ans=q, c=rvar, &
                             crank=TypeFEVariableVector)

  !! Calculate hmin and hmax

  CALL GetHminHmax(obj=obj, hmax=hmax, hmin=hmin)

  DO ii = 1, SIZE(h, 1)
    areal = SUM(ABS(q(:, :, ii)))
    !! zero direction: areal is zero up to round-off
    IF (areal .LE. zero) THEN
      h(ii) = hmin(ii)
    ELSE
      h(ii) = 2.0_DFP / areal
    END IF
  END DO

  IF (ALLOCATED(r)) DEALLOCATE (r)
  IF (ALLOCATED(q)) DEALLOCATE (q)
  IF (ALLOCATED(hmin)) DEALLOCATE (hmin)
  IF (ALLOCATED(hmax)) DEALLOCATE (hmax)
  CALL DEALLOCATE (rvar)
END SUBROUTINE obj_GetHRGNParamSpaceTimeHelper

!----------------------------------------------------------------------------
!                                                               getHRGNParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetHRGNParam1
SELECT TYPE (obj)

TYPE IS (ElemshapeData_)

  CALL obj_GetHRGNParamSpaceHelper(obj=obj, h=h, val=val, opt=opt)

CLASS IS (STElemshapeData_)

  CALL obj_GetHRGNParamSpaceTimeHelper(obj=obj, h=h, val=val, opt=opt)
END SELECT
END PROCEDURE obj_GetHRGNParam1

!----------------------------------------------------------------------------
!                                                               getHRGNParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetHRGNParam2
REAL(DFP), ALLOCATABLE :: ans(:)

CALL GetHRGNParam(obj=obj, h=ans, val=val, opt=opt)
h = QuadratureVariable(ans, TypeFEVariableScalar, TypeFEVariableSpace)
IF (ALLOCATED(ans)) DEALLOCATE (ans)
END PROCEDURE obj_GetHRGNParam2

!----------------------------------------------------------------------------
!                                                               getHRGNParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetHRGNParam3
INTEGER(I4B) :: ii, nips
REAL(DFP), ALLOCATABLE :: avec(:)

!! main

!! empty obj: return an empty h, do not read obj(1)

IF (SIZE(obj) .EQ. 0) THEN
  IF (ALLOCATED(h)) DEALLOCATE (h)
  ALLOCATE (h(0, 0))
  RETURN
END IF

nips = obj(1)%nips
CALL Reallocate(h, nips, SIZE(obj))

DO ii = 1, SIZE(obj)
  CALL GetHRGNParam( &
    & obj = obj(ii), &
    & h = avec, &
    & val = val, &
    & opt = opt)

  h(1:nips, ii) = avec(1:nips)
END DO

IF (ALLOCATED(avec)) DEALLOCATE (avec)
END PROCEDURE obj_GetHRGNParam3

!----------------------------------------------------------------------------
!                                                               getHRGNParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetHRGNParam4
REAL(DFP), ALLOCATABLE :: ans(:, :)

CALL GetHRGNParam(obj=obj, h=ans, val=val, opt=opt)

h = QuadratureVariable( &
  & ans, &
  & TypeFEVariableScalar, &
  & TypeFEVariableSpaceTime)

IF (ALLOCATED(ans)) DEALLOCATE (ans)
END PROCEDURE obj_GetHRGNParam4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
