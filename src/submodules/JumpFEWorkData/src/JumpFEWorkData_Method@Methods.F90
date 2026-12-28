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
! summary: Methods of JumpFEWorkData_

SUBMODULE(JumpFEWorkData_Method) Methods
USE BaseType, ONLY: math => TypeMathOpt
USE Display_Method, ONLY: DisplayValue => Display
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataDeallocate => DEALLOCATE
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataDisplay => Display
USE FaceFEWorkData_Method, ONLY: FaceFEWorkDataInitiate => Initiate
USE ReallocateUtility, ONLY: Reallocate
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: defaultSlavePointMethod = 2

CONTAINS

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Initiate
obj%isInit = math%yes
CALL FaceFEWorkDataInitiate(obj=obj%master, maxFeCon=maxFeCon, &
                            maxGeoFeCon=maxGeoFeCon)
CALL FaceFEWorkDataInitiate(obj=obj%slave, maxFeCon=maxFeCon, &
                            maxGeoFeCon=maxGeoFeCon)
CALL Reallocate(obj%fecon, 2 * maxFeCon)
obj%facetElement = 0
obj%fecon_tsize = 0
obj%slavePointMethod = defaultSlavePointMethod
IF (PRESENT(slavePointMethod)) obj%slavePointMethod = slavePointMethod
END PROCEDURE obj_Initiate

!----------------------------------------------------------------------------
!                                                                 Deallocate
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Deallocate
obj%isInit = math%no
CALL FaceFEWorkDataDeallocate(obj%master)
CALL FaceFEWorkDataDeallocate(obj%slave)
IF (ALLOCATED(obj%fecon)) DEALLOCATE (obj%fecon)
obj%facetElement = 0
obj%fecon_tsize = 0
obj%slavePointMethod = defaultSlavePointMethod
END PROCEDURE obj_Deallocate

!----------------------------------------------------------------------------
!                                                                    Display
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_Display
CALL DisplayValue(msg, unitNo=unitNo)
CALL DisplayValue(obj%isInit, "IsInitiated: ", unitNo=unitNo)

IF (.NOT. obj%isInit) RETURN

CALL DisplayValue(obj%facetElement, "facetElement: ", unitNo=unitNo)
CALL DisplayValue(obj%slavePointMethod, "slavePointMethod: ", &
                  unitNo=unitNo)

IF (ALLOCATED(obj%fecon)) THEN
  CALL DisplayValue(obj%fecon(1:obj%fecon_tsize), "fecon: ", &
                    unitNo=unitNo)
END IF

CALL FaceFEWorkDataDisplay(obj%master, "master: ", unitNo=unitNo, &
                           full=full)
CALL FaceFEWorkDataDisplay(obj%slave, "slave: ", unitNo=unitNo, full=full)
END PROCEDURE obj_Display

!----------------------------------------------------------------------------
!                                                            Include Errors
!----------------------------------------------------------------------------

END SUBMODULE Methods
