! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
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

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Methods of CellFEWorkData_

SUBMODULE(CellFEWorkData_Method) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: DisplayValue => Display
USE ElemshapeData_Method, ONLY: ElemshapeDataDeallocate => DEALLOCATE
USE ElemshapeData_Method, ONLY: ElemshapeDataDisplay => Display
USE QuadraturePoint_Method, ONLY: QuadraturePointDeallocate => DEALLOCATE
USE QuadraturePoint_Method, ONLY: QuadraturePointDisplay => Display
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
obj%isInit = math%yes
CALL Reallocate(obj%fecon, maxFeCon)
CALL Reallocate(obj%geofecon, maxGeoFeCon)
CALL Reallocate(obj%xij, 3, maxGeoFeCon)
obj%globalCell = 0
obj%localCell = 0
obj%elemTopo = 0
obj%order_tsize = 0
obj%fecon_tsize = 0
obj%geofecon_tsize = 0
obj%xij_nrow = 0
obj%xij_ncol = 0
obj%order = 0
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
obj%isInit = math%no
obj%globalCell = 0
obj%localCell = 0
obj%elemTopo = 0
obj%order_tsize = 0
obj%fecon_tsize = 0
obj%geofecon_tsize = 0
obj%xij_nrow = 0
obj%xij_ncol = 0
obj%order = 0
IF (ALLOCATED(obj%fecon)) DEALLOCATE (obj%fecon)
IF (ALLOCATED(obj%geofecon)) DEALLOCATE (obj%geofecon)
IF (ALLOCATED(obj%xij)) DEALLOCATE (obj%xij)
CALL QuadraturePointDeallocate(obj%quad)
CALL ElemshapeDataDeallocate(obj%elemsd)
CALL ElemshapeDataDeallocate(obj%geoElemsd)
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
LOGICAL(LGT) :: full0

CALL DisplayValue(msg, unitNo=unitNo)
CALL DisplayValue(obj%isInit, "IsInitiated: ", unitNo=unitNo)

IF (.NOT. obj%isInit) THEN
  RETURN
END IF

full0 = .FALSE.

IF (PRESENT(full)) full0 = full

CALL DisplayValue(obj%globalCell, "globalCell: ", unitNo=unitNo)
CALL DisplayValue(obj%localCell, "localCell: ", unitNo=unitNo)
CALL DisplayValue(obj%elemTopo, "elemTopo: ", unitNo=unitNo)
CALL DisplayValue(obj%order(1:obj%order_tsize), "order: ", unitNo=unitNo)

IF (ALLOCATED(obj%fecon)) THEN
  CALL DisplayValue(obj%fecon(1:obj%fecon_tsize), "fecon: ", unitNo=unitNo)
END IF

IF (ALLOCATED(obj%geofecon)) THEN
  CALL DisplayValue(obj%geofecon(1:obj%geofecon_tsize), "geofecon: ", &
                    unitNo=unitNo)
END IF

IF (ALLOCATED(obj%xij)) THEN
  CALL DisplayValue(obj%xij(1:obj%xij_nrow, 1:obj%xij_ncol), "xij: ", &
                    unitNo=unitNo)
END IF

IF (.NOT. full0) RETURN

CALL QuadraturePointDisplay(obj%quad, "quad: ", unitNo=unitNo)
CALL ElemshapeDataDisplay(obj%elemsd, "elemsd: ", unitNo=unitNo)
CALL ElemshapeDataDisplay(obj%geoElemsd, "geoElemsd: ", unitNo=unitNo)
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
