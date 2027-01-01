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

!> author: Vikas Sharma, Ph. D.
! date: 4 March 2021
! summary: Constructor method for ElemshapeData_ and STElemshapeData_

SUBMODULE(ElemshapeDataConstructor_Method) Methods
USE ElemshapeDataLagrange_Method, ONLY: LagrangeElemShapeData
USE ErrorHandling, ONLY: Errormsg
USE GlobalData, ONLY: stderr
USE ReallocateUtility, ONLY: Reallocate
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Allocate
LOGICAL(LGT) :: isok

CALL Reallocate(obj%N, nns, nips)
CALL Reallocate(obj%NLaplacian, nns, nips)
CALL Reallocate(obj%dNdXi, nns, xidim, nips)
CALL Reallocate(obj%normal, 3, nips)
CALL Reallocate(obj%dNdXt, nns, nsd, nips)
CALL Reallocate(obj%jacobian, nsd, xidim, nips)
CALL Reallocate(obj%js, nips)
CALL Reallocate(obj%thickness, nips)
obj%thickness = 1.0_DFP
CALL Reallocate(obj%coord, nsd, nips)
CALL Reallocate(obj%ws, nips)
obj%nsd = nsd
obj%xidim = xidim
obj%nips = nips
obj%nns = nns

isok = PRESENT(nnt)
IF (.NOT. isok) RETURN

SELECT TYPE (obj)
TYPE is (STElemShapeData_)
  obj%nnt = nnt
  CALL Reallocate(obj%T, nnt)
  CALL Reallocate(obj%dTdTheta, nnt)
  CALL Reallocate(obj%dNTdt, nns, nnt, nips)
  CALL Reallocate(obj%dNTdXt, nns, nnt, nsd, nips)
END SELECT
END PROCEDURE obj_Allocate

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate1
CHARACTER(4) :: interpol0
LOGICAL(LGT) :: isok

! the first four letters give the family, as in BaseInterpolation_Method
interpol0 = UpperCase(ADJUSTL(interpolType))

isok = UpperCase(TRIM(ADJUSTL(continuityType))) .EQ. "H1" &
       .AND. interpol0 .EQ. "LAGR"

IF (.NOT. isok) THEN
  CALL ErrorMsg(msg="No case found for continuityType="//continuityType// &
                " and interpolType="//interpolType, file=__FILE__, &
                routine="obj_Initiate1()", line=__LINE__, unitno=stderr)
  ERROR STOP
END IF

CALL LagrangeElemShapeData(obj=obj, quad=quad, refelem=refelem, &
                           order=refelem%order)
END PROCEDURE obj_Initiate1

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate2
INTEGER(I4B) :: ii, jj, kk, nns, nsd, xidim, nips, nnt, ll
LOGICAL(LGT) :: isok

nns = obj2%nns
nsd = obj2%nsd
xidim = obj2%xidim
nips = obj2%nips

! without nnt, obj_Allocate does not change the time data of obj1
SELECT TYPE (obj2)
TYPE is (STElemShapeData_)
  nnt = obj2%nnt
  CALL obj_Allocate(obj=obj1, nsd=nsd, xidim=xidim, nns=nns, &
                    nips=nips, nnt=nnt)
CLASS DEFAULT
  CALL obj_Allocate(obj=obj1, nsd=nsd, xidim=xidim, nns=nns, nips=nips)
END SELECT

isok = ALLOCATED(obj2%N)
IF (isok) THEN
  obj1%N(1:nns, 1:nips) = obj2%N(1:nns, 1:nips)
END IF

isok = ALLOCATED(obj2%NLaplacian)
IF (isok) THEN
  obj1%NLaplacian(1:nns, 1:nips) = obj2%NLaplacian(1:nns, 1:nips)
END IF

isok = ALLOCATED(obj2%dNdXi)
IF (isok) THEN
  obj1%dNdXi(1:nns, 1:xidim, 1:nips) = obj2%dNdXi(1:nns, 1:xidim, 1:nips)
END IF

isok = ALLOCATED(obj2%dNdXt)
IF (isok) THEN
  obj1%dNdXt(1:nns, 1:nsd, 1:nips) = obj2%dNdXt(1:nns, 1:nsd, 1:nips)
END IF

isok = ALLOCATED(obj2%jacobian)
IF (isok) THEN
  obj1%jacobian(1:nsd, 1:xidim, 1:nips) = obj2%jacobian(1:nsd, &
                                                        1:xidim, 1:nips)
END IF

DO CONCURRENT(ii=1:nips)
  obj1%js(ii) = obj2%js(ii)
  obj1%ws(ii) = obj2%ws(ii)
  obj1%thickness(ii) = obj2%thickness(ii)
  obj1%coord(1:nsd, ii) = obj2%coord(1:nsd, ii)
  obj1%normal(1:3, ii) = obj2%normal(1:3, ii)
END DO

SELECT TYPE (obj1)
TYPE is (STElemShapeData_)
  SELECT TYPE (obj2)
  TYPE is (STElemShapeData_)
    obj1%wt = obj2%wt
    obj1%jt = obj2%jt
    obj1%nnt = obj2%nnt
    nnt = obj1%nnt

    isok = ALLOCATED(obj2%T)
    IF (isok) THEN
      obj1%T(1:nnt) = obj2%T(1:nnt)
    END IF

    isok = ALLOCATED(obj2%dTdTheta)
    IF (isok) THEN
      obj1%dTdTheta(1:nnt) = obj2%dTdTheta(1:nnt)
    END IF

    isok = ALLOCATED(obj2%dNTdt)
    IF (isok) THEN
      DO CONCURRENT(ii=1:nns, jj=1:nnt, kk=1:nips)
        obj1%dNTdt(ii, jj, kk) = obj2%dNTdt(ii, jj, kk)
      END DO
    END IF

    isok = ALLOCATED(obj2%dNTdXt)
    IF (isok) THEN
      DO CONCURRENT(ii=1:nns, jj=1:nnt, kk=1:nsd, ll=1:nips)
        obj1%dNTdXt(ii, jj, kk, ll) = obj2%dNTdXt(ii, jj, kk, ll)
      END DO
    END IF

  END SELECT
END SELECT
END PROCEDURE obj_Initiate2

!----------------------------------------------------------------------------
!                                                                 Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate3
LOGICAL(LGT) :: isok
INTEGER(I4B) :: tip, ip, nnt, tsize

tip = elemsd%nips

isok = ALLOCATED(obj)
IF (isok) THEN
  tsize = SIZE(obj)

  DO ip = 1, tsize
    CALL DEALLOCATE (obj(ip))
  END DO

  DEALLOCATE (obj)
END IF

ALLOCATE (obj(tip))

nnt = elemsd%nns

DO ip = 1, tip
  obj(ip)%jt = elemsd%js(ip)
  obj(ip)%wt = elemsd%ws(ip)
  obj(ip)%nnt = nnt

  CALL Reallocate(obj(ip)%T, nnt)
  obj(ip)%T(1:nnt) = elemsd%N(1:nnt, ip)

  CALL Reallocate(obj(ip)%dTdTheta, nnt)
  obj(ip)%dTdTheta(1:nnt) = elemsd%dNdXi(1:nnt, 1, ip)
END DO

END PROCEDURE obj_Initiate3

!----------------------------------------------------------------------------
!                                                             Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
IF (ALLOCATED(obj%normal)) DEALLOCATE (obj%normal)
IF (ALLOCATED(obj%N)) DEALLOCATE (obj%N)
IF (ALLOCATED(obj%NLaplacian)) DEALLOCATE (obj%NLaplacian)
IF (ALLOCATED(obj%dNdXi)) DEALLOCATE (obj%dNdXi)
IF (ALLOCATED(obj%dNdXt)) DEALLOCATE (obj%dNdXt)
IF (ALLOCATED(obj%jacobian)) DEALLOCATE (obj%jacobian)
IF (ALLOCATED(obj%js)) DEALLOCATE (obj%js)
IF (ALLOCATED(obj%ws)) DEALLOCATE (obj%ws)
IF (ALLOCATED(obj%thickness)) DEALLOCATE (obj%thickness)
IF (ALLOCATED(obj%coord)) DEALLOCATE (obj%coord)

obj%nsd = 0
obj%xidim = 0
obj%nips = 0
obj%nns = 0
SELECT TYPE (obj)
TYPE IS (STElemShapeData_)
  obj%nnt = 0
  obj%wt = 0
  obj%jt = 0
  IF (ALLOCATED(obj%T)) DEALLOCATE (obj%T)
  IF (ALLOCATED(obj%dTdTheta)) DEALLOCATE (obj%dTdTheta)
  IF (ALLOCATED(obj%dNTdt)) DEALLOCATE (obj%dNTdt)
  IF (ALLOCATED(obj%dNTdXt)) DEALLOCATE (obj%dNTdXt)
END SELECT
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
