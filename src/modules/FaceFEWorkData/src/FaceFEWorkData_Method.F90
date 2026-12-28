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
!

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Methods of FaceFEWorkData_

MODULE FaceFEWorkData_Method
USE BaseType, ONLY: FaceFEWorkData_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: Initiate
PUBLIC :: DEALLOCATE
PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                          Initiate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Allocate the arrays of FaceFEWorkData_
!
! Calls `Initiate` of [[CellFEWorkData_]] for the parent part, then sets
! `localFace`, `faceOrient_tsize`, `faceOrient`, `faceMeasure` and
! `cellMeasure` to zero. It does not change `facetQuad`, `facetElemsd`
! or `geoFacetElemsd`.
!
! Examples
!
! - [test 1](|base|FaceFEWorkData/examples/Initiate_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate(obj, maxFeCon, maxGeoFeCon)
    TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
    !! face work data
    INTEGER(I4B), INTENT(IN) :: maxFeCon
    !! largest number of degrees of freedom of the solution on a cell
    INTEGER(I4B), INTENT(IN) :: maxGeoFeCon
    !! largest number of degrees of freedom of the geometry on a cell
  END SUBROUTINE obj_Initiate
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Deallocate FaceFEWorkData_
!
! Calls `DEALLOCATE` of [[CellFEWorkData_]] for the parent part, then
! frees `facetQuad`, `facetElemsd` and `geoFacetElemsd` and sets the
! other components to zero.
!
! Examples
!
! - [test 1](|base|FaceFEWorkData/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    TYPE(FaceFEWorkData_), INTENT(INOUT) :: obj
    !! face work data
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Display FaceFEWorkData_
!
! Calls `Display` of [[CellFEWorkData_]] for the parent part, then shows
! the face components. If `full` is true, it also displays `facetQuad`,
! `facetElemsd` and `geoFacetElemsd`.
!
! Examples
!
! - [test 1](|base|FaceFEWorkData/examples/Initiate_test_1.F90)

INTERFACE Display
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo, full)
    TYPE(FaceFEWorkData_), INTENT(IN) :: obj
    !! face work data
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is stdout
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
    !! if true, also display the quadrature and shape data; default false
  END SUBROUTINE obj_Display
END INTERFACE Display

END MODULE FaceFEWorkData_Method
