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
! summary: Methods of JumpFEWorkData_

MODULE JumpFEWorkData_Method
USE BaseType, ONLY: JumpFEWorkData_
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
! summary: Allocate the arrays of JumpFEWorkData_
!
! Calls `Initiate` of [[FaceFEWorkData_]] for `master` and `slave`, and
! allocates `fecon` with `2 * maxFeCon` entries. It sets `facetElement`
! and `fecon_tsize` to zero and `slavePointMethod` to the given value.
!
! Examples
!
! - [test 1](|base|JumpFEWorkData/examples/Initiate_test_1.F90)
!
! See also: [[obj_Deallocate]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE obj_Initiate(obj, maxFeCon, maxGeoFeCon, &
                                      slavePointMethod)
    TYPE(JumpFEWorkData_), INTENT(INOUT) :: obj
    !! jump work data
    INTEGER(I4B), INTENT(IN) :: maxFeCon
    !! largest number of degrees of freedom of the solution on a cell
    INTEGER(I4B), INTENT(IN) :: maxGeoFeCon
    !! largest number of degrees of freedom of the geometry on a cell
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: slavePointMethod
    !! 1: inverse of the geometry map, 2: face orientation codes;
    !! default 2
  END SUBROUTINE obj_Initiate
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                        Deallocate@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Deallocate JumpFEWorkData_
!
! Calls `DEALLOCATE` of [[FaceFEWorkData_]] for `master` and `slave`,
! frees `fecon`, and resets the other components to their defaults.
!
! Examples
!
! - [test 1](|base|JumpFEWorkData/examples/Initiate_test_1.F90)
!
! See also: [[obj_Initiate]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE obj_Deallocate(obj)
    TYPE(JumpFEWorkData_), INTENT(INOUT) :: obj
    !! jump work data
  END SUBROUTINE obj_Deallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                           Display@Methods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-28
! summary: Display JumpFEWorkData_
!
! Shows `facetElement`, `slavePointMethod` and `fecon(1:fecon_tsize)`,
! then calls `Display` of [[FaceFEWorkData_]] for `master` and `slave`
! with the same `full`.
!
! Examples
!
! - [test 1](|base|JumpFEWorkData/examples/Initiate_test_1.F90)

INTERFACE Display
  MODULE SUBROUTINE obj_Display(obj, msg, unitNo, full)
    TYPE(JumpFEWorkData_), INTENT(IN) :: obj
    !! jump work data
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed first
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitNo
    !! unit number, default is stdout
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: full
    !! if true, also display the quadrature and shape data; default false
  END SUBROUTINE obj_Display
END INTERFACE Display

END MODULE JumpFEWorkData_Method
