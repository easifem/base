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
! summary: Methods of FaceFEWorkData_

SUBMODULE(FaceFEWorkData_Method) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE CellFEWorkData_Method, ONLY: CellFEWorkDataDeallocate => DEALLOCATE
USE CellFEWorkData_Method, ONLY: CellFEWorkDataDisplay => Display
USE CellFEWorkData_Method, ONLY: CellFEWorkDataInitiate => Initiate
USE Display_Method, ONLY: DisplayValue => Display
USE ElemshapeData_Method, ONLY: ElemshapeDataDeallocate => DEALLOCATE
USE ElemshapeData_Method, ONLY: ElemshapeDataDisplay => Display
USE QuadraturePoint_Method, ONLY: QuadraturePointDeallocate => DEALLOCATE
USE QuadraturePoint_Method, ONLY: QuadraturePointDisplay => Display
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
CALL CellFEWorkDataInitiate(obj=obj%CellFEWorkData_, maxFeCon=maxFeCon, &
                            maxGeoFeCon=maxGeoFeCon)
obj%localFace = 0
obj%faceOrient_tsize = 0
obj%faceOrient = 0
obj%faceMeasure = math%zero
obj%cellMeasure = math%zero
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
CALL CellFEWorkDataDeallocate(obj%CellFEWorkData_)
obj%localFace = 0
obj%faceOrient_tsize = 0
obj%faceOrient = 0
obj%faceMeasure = math%zero
obj%cellMeasure = math%zero
CALL QuadraturePointDeallocate(obj%facetQuad)
CALL ElemshapeDataDeallocate(obj%facetElemsd)
CALL ElemshapeDataDeallocate(obj%geoFacetElemsd)
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
LOGICAL(LGT) :: full0

full0 = .FALSE.
IF (PRESENT(full)) full0 = full

CALL CellFEWorkDataDisplay(obj%CellFEWorkData_, msg, unitNo=unitNo, &
                           full=full0)

IF (.NOT. obj%isInit) RETURN

CALL DisplayValue(obj%localFace, "localFace: ", unitNo=unitNo)
CALL DisplayValue(obj%faceOrient(1:obj%faceOrient_tsize), "faceOrient: ", &
                  unitNo=unitNo)
CALL DisplayValue(obj%faceMeasure, "faceMeasure: ", unitNo=unitNo)
CALL DisplayValue(obj%cellMeasure, "cellMeasure: ", unitNo=unitNo)

IF (.NOT. full0) RETURN

CALL QuadraturePointDisplay(obj%facetQuad, "facetQuad: ", unitNo=unitNo)
CALL ElemshapeDataDisplay(obj%facetElemsd, "facetElemsd: ", unitNo=unitNo)
CALL ElemshapeDataDisplay(obj%geoFacetElemsd, "geoFacetElemsd: ", &
                          unitNo=unitNo)
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------
END SUBMODULE Methods
