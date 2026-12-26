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

SUBMODULE(ElemshapeData_HminHmaxMethods) Methods
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE BaseType, ONLY: TypeFEVariableSpaceTime
USE EigenUtility, ONLY: SymEigenValuesUpto3
USE FEVariable_Method, ONLY: QuadratureVariable
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                               GetHminHmax
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax1
INTEGER(I4B) :: ii, nips, nsd, xidim
REAL(DFP), ALLOCATABLE :: w(:)
!! w: eigenvalues of TRANSPOSE(J) * J, shape (xidim)

!! Main

!! The arrays of obj can be larger than the stored data, so take the
!! sizes from obj and not from the arrays.

nips = obj%nips
nsd = obj%nsd
xidim = obj%xidim

CALL Reallocate(hmax, nips, hmin, nips)

!! TRANSPOSE(J) * J is xidim x xidim. It is regular when the map is
!! regular, also for xidim < nsd. Its eigenvalues are the squared
!! singular values of J.

DO ii = 1, nips
  w = SymEigenValuesUpto3( &
      MATMUL(TRANSPOSE(obj%jacobian(1:nsd, 1:xidim, ii)), &
             obj%jacobian(1:nsd, 1:xidim, ii)))
  hmax(ii) = 2.0_DFP * SQRT(MAXVAL(w))
  hmin(ii) = 2.0_DFP * SQRT(MINVAL(w))
END DO

IF (ALLOCATED(w)) DEALLOCATE (w)
END PROCEDURE elemsd_GetHminHmax1

!----------------------------------------------------------------------------
!                                                               GetHminHmax
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax2
INTEGER(I4B) :: ii, nips, nsd
REAL(DFP), ALLOCATABLE :: w(:)
!! eigenvalues of G(1:nsd, 1:nsd, ii)

!! Main

nips = obj%nips
nsd = obj%nsd

CALL Reallocate(hmax, nips, hmin, nips)

!! eigenvalues of the given G at each point

DO ii = 1, nips
  w = SymEigenValuesUpto3(G(1:nsd, 1:nsd, ii))
  hmax(ii) = 2.0_DFP / SQRT(MINVAL(w))
  hmin(ii) = 2.0_DFP / SQRT(MAXVAL(w))
END DO

IF (ALLOCATED(w)) DEALLOCATE (w)
END PROCEDURE elemsd_GetHminHmax2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax3
REAL(DFP), ALLOCATABLE :: hmax0(:), hmin0(:)

CALL GetHminHmax(obj=obj, hmax=hmax0, hmin=hmin0)

hmax = QuadratureVariable(hmax0, TypeFEVariableScalar, &
                          TypeFEVariableSpace)
hmin = QuadratureVariable(hmin0, TypeFEVariableScalar, &
                          TypeFEVariableSpace)
END PROCEDURE elemsd_GetHminHmax3

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax6
REAL(DFP), ALLOCATABLE :: hmax0(:), hmin0(:)

CALL GetHminHmax(obj=obj, hmax=hmax0, hmin=hmin0, G=G)

hmax = QuadratureVariable(hmax0, TypeFEVariableScalar, &
                          TypeFEVariableSpace)
hmin = QuadratureVariable(hmin0, TypeFEVariableScalar, &
                          TypeFEVariableSpace)
END PROCEDURE elemsd_GetHminHmax6

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax4
INTEGER(I4B) :: ii, nips, nipt
REAL(DFP), ALLOCATABLE :: hmax0(:), hmin0(:)

nips = obj(1)%nips
nipt = SIZE(obj)

CALL Reallocate(hmax, nips, nipt)
CALL Reallocate(hmin, nips, nipt)

DO ii = 1, SIZE(obj)
  CALL GetHminHmax(obj=obj(ii), hmax=hmax0, hmin=hmin0)
  hmax(1:nips, ii) = hmax0(1:nips)
  hmin(1:nips, ii) = hmin0(1:nips)
END DO

IF (ALLOCATED(hmax0)) DEALLOCATE (hmax0)
IF (ALLOCATED(hmin0)) DEALLOCATE (hmin0)
END PROCEDURE elemsd_GetHminHmax4

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax7
INTEGER(I4B) :: ii, nips, nipt
REAL(DFP), ALLOCATABLE :: hmax0(:), hmin0(:)

nips = obj(1)%nips
nipt = SIZE(obj)

CALL Reallocate(hmax, nips, nipt)
CALL Reallocate(hmin, nips, nipt)

DO ii = 1, SIZE(obj)
  CALL GetHminHmax(obj=obj(ii), hmax=hmax0, hmin=hmin0, G=G(:, :, :, ii))
  hmax(1:nips, ii) = hmax0(1:nips)
  hmin(1:nips, ii) = hmin0(1:nips)
END DO

IF (ALLOCATED(hmax0)) DEALLOCATE (hmax0)
IF (ALLOCATED(hmin0)) DEALLOCATE (hmin0)
END PROCEDURE elemsd_GetHminHmax7

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax5
REAL(DFP), ALLOCATABLE :: hmax0(:, :), hmin0(:, :)

CALL GetHminHmax(obj=obj, hmax=hmax0, hmin=hmin0)

hmin = QuadratureVariable(hmin0, TypeFEVariableScalar, &
                          TypeFEVariableSpaceTime)

hmax = QuadratureVariable(hmax0, TypeFEVariableScalar, &
                          TypeFEVariableSpaceTime)

IF (ALLOCATED(hmax0)) DEALLOCATE (hmax0)
IF (ALLOCATED(hmin0)) DEALLOCATE (hmin0)
END PROCEDURE elemsd_GetHminHmax5

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE elemsd_GetHminHmax8
REAL(DFP), ALLOCATABLE :: hmax0(:, :), hmin0(:, :)

CALL GetHminHmax(obj=obj, hmax=hmax0, hmin=hmin0, G=G)

hmin = QuadratureVariable(hmin0, TypeFEVariableScalar, &
                          TypeFEVariableSpaceTime)

hmax = QuadratureVariable(hmax0, TypeFEVariableScalar, &
                          TypeFEVariableSpaceTime)

IF (ALLOCATED(hmax0)) DEALLOCATE (hmax0)
IF (ALLOCATED(hmin0)) DEALLOCATE (hmin0)
END PROCEDURE elemsd_GetHminHmax8

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
