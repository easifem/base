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
! summary: Methods of CellFEWorkData_

MODULE CellFEWorkData_Method
USE BaseType, ONLY: CellFEWorkData_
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
! summary: Allocate the arrays of CellFEWorkData_
!
! Allocates `fecon`, `geofecon` and `xij` for the largest cell of a
! mesh, so that the fill method can reuse them for every cell.
! `xij` gets 3 rows and `maxGeoFeCon` columns. The routine sets the
! counters, `elemTopo` and `order` to zero. It does not change `quad`,
! `elemsd` or `geoElemsd`.
!
! Examples
!
! - [test 1](|base|CellFEWorkData/examples/Initiate_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate(obj, maxFeCon, maxGeoFeCon)
    TYPE(CellFEWorkData_), INTENT(INOUT) :: obj
    !! cell work data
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
! summary: Deallocate CellFEWorkData_
!
! Deallocates all arrays, including those of `quad`, `elemsd` and
! `geoElemsd`, and sets all integer components to zero.
!
! Examples
!
! - [test 1](|base|CellFEWorkData/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    TYPE(CellFEWorkData_), INTENT(INOUT) :: obj
    !! cell work data
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Display CellFEWorkData_
!
! Displays the scalar components and the part of each array in use.
! If `full` is true, it also displays `quad`, `elemsd` and `geoElemsd`.
!
! Examples
!
! - [test 1](|base|CellFEWorkData/examples/Initiate_test_1.F90)

INTERFACE Display
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo, full)
    TYPE(CellFEWorkData_), INTENT(IN) :: obj
    !! cell work data
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is stdout
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
    !! if true, also display quad, elemsd and geoElemsd; default false
  END SUBROUTINE obj_Display
END INTERFACE Display

END MODULE CellFEWorkData_Method
