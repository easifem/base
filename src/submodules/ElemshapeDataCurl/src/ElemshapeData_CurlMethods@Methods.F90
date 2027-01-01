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


SUBMODULE(ElemshapeData_CurlMethods) Methods
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableSpaceTime
USE BaseType, ONLY: TypeFEVariableVector
USE ElemshapeData_GradientMethods, ONLY: GetSpatialGradient
USE FEVariable_Method, ONLY: QuadratureVariable
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                    GetCurl
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCurl1
REAL(DFP), ALLOCATABLE :: grad(:, :, :), r2(:, :)
INTEGER(I4B) :: ncurl

IF (.NOT. IsValidInput(nsd=obj%nsd, val=val)) RETURN

SELECT TYPE (obj)
CLASS IS (STElemShapeData_)
  CALL GetSpatialGradient(obj=obj, ans=grad, val=val, &
                          valRank=TypeFEVariableVector)
CLASS DEFAULT
  CALL GetSpatialGradient(obj=obj, ans=grad, val=val, &
                          valRank=TypeFEVariableVector)
END SELECT

ncurl = GetCurlSize(obj%nsd)
CALL Reallocate(r2, ncurl, obj%nips)
CALL SetCurl(grad=grad, nsd=obj%nsd, nips=obj%nips, ans=r2)

IF (ncurl .EQ. 1) THEN
  ans = QuadratureVariable(r2(1, :), TypeFEVariableScalar, &
                           TypeFEVariableSpace)
ELSE
  ans = QuadratureVariable(r2, TypeFEVariableVector, TypeFEVariableSpace)
END IF
END PROCEDURE obj_GetCurl1

!----------------------------------------------------------------------------
!                                                                    GetCurl
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_GetCurl2
REAL(DFP), ALLOCATABLE :: grad(:, :, :), r3(:, :, :)
INTEGER(I4B) :: ipt, nipt, nsd, maxnips, ncurl

nipt = SIZE(obj)
nsd = 0
maxnips = 0
DO ipt = 1, nipt
  nsd = MAX(nsd, obj(ipt)%nsd)
  maxnips = MAX(maxnips, obj(ipt)%nips)
END DO

IF (.NOT. IsValidInput(nsd=nsd, val=val)) RETURN

! Reallocate gives zeros, so a time point with fewer quadrature points
! leaves zeros
ncurl = GetCurlSize(nsd)
CALL Reallocate(r3, ncurl, maxnips, nipt)
DO ipt = 1, nipt
  CALL GetSpatialGradient(obj=obj(ipt), ans=grad, val=val, &
                          valRank=TypeFEVariableVector)
  CALL SetCurl(grad=grad, nsd=nsd, nips=obj(ipt)%nips, ans=r3(:, :, ipt))
END DO

IF (ncurl .EQ. 1) THEN
  ans = QuadratureVariable(r3(1, :, :), TypeFEVariableScalar, &
                           TypeFEVariableSpaceTime)
ELSE
  ans = QuadratureVariable(r3, TypeFEVariableVector, &
                           TypeFEVariableSpaceTime)
END IF
END PROCEDURE obj_GetCurl2

!----------------------------------------------------------------------------
!                                                                       Curl
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Curl1
CALL GetCurl(obj=obj, ans=ans, val=val)
END PROCEDURE obj_Curl1

!----------------------------------------------------------------------------
!                                                                       Curl
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Curl2
CALL GetCurl(obj=obj, ans=ans, val=val)
END PROCEDURE obj_Curl2

!----------------------------------------------------------------------------
!                                                               IsValidInput
!----------------------------------------------------------------------------

! True when `val` is a vector with `nsd` components and `nsd` is 2 or 3.
! In a Debug build, any other input stops the program.

PURE FUNCTION IsValidInput(nsd, val) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nsd
  !! spatial dimension
  TYPE(FEVariable_), INTENT(IN) :: val
  !! FEVariable whose curl is requested
  LOGICAL(LGT) :: ans
  !! true if the curl is defined

  ans = val%RANK .EQ. fevaropt%vector .AND. val%s(1) .EQ. nsd .AND. &
        (nsd .EQ. 2 .OR. nsd .EQ. 3)

#ifdef DEBUG_VER
  IF (.NOT. ans) THEN
    ERROR STOP 'GetCurl: val should be a vector with nsd (2 or 3) components'
  END IF
#endif
END FUNCTION IsValidInput

!----------------------------------------------------------------------------
!                                                                GetCurlSize
!----------------------------------------------------------------------------

! Number of components of the curl, 1 in 2D and 3 in 3D

PURE FUNCTION GetCurlSize(nsd) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: nsd
  !! spatial dimension, 2 or 3
  INTEGER(I4B) :: ans
  !! number of components of the curl

  ans = 1
  IF (nsd .EQ. 3) ans = 3
END FUNCTION GetCurlSize

!----------------------------------------------------------------------------
!                                                                    SetCurl
!----------------------------------------------------------------------------

! Computes the curl from the gradient at each quadrature point

PURE SUBROUTINE SetCurl(grad, nsd, nips, ans)
  REAL(DFP), INTENT(IN) :: grad(:, :, :)
  !! gradient, grad(i, j, ips) is the derivative of v_i along x_j
  INTEGER(I4B), INTENT(IN) :: nsd
  !! spatial dimension, 2 or 3
  INTEGER(I4B), INTENT(IN) :: nips
  !! number of quadrature points
  REAL(DFP), INTENT(INOUT) :: ans(:, :)
  !! curl, ans(1, nips) in 2D and ans(3, nips) in 3D

  INTEGER(I4B) :: ips

  IF (nsd .EQ. 2) THEN
    DO ips = 1, nips
      ans(1, ips) = grad(2, 1, ips) - grad(1, 2, ips)
    END DO
    RETURN
  END IF

  DO ips = 1, nips
    ans(1, ips) = grad(3, 2, ips) - grad(2, 3, ips)
    ans(2, ips) = grad(1, 3, ips) - grad(3, 1, ips)
    ans(3, ips) = grad(2, 1, ips) - grad(1, 2, ips)
  END DO
END SUBROUTINE SetCurl

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
