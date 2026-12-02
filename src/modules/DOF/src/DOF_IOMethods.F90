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

MODULE DOF_IOMethods
USE BaseType, ONLY: DOF_
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE
PRIVATE

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-29
! summary: Display the content of a [[DOF_]] object
!
! Writes `msg`, then describes `obj`. If `obj%map` is not allocated,
! it reports this and returns.
!
! Otherwise it writes the number of physical variables. For each one it
! writes the name, the space components, the time components and the
! total number of nodes. For a negative space component it writes
! `Scalar`.
!
! Last, it writes the storage format and the value map.
!
! Examples
!
! - [test 1](|base|DOF/examples/Display_test_1.F90)
!
! See also: [[dof_Display2]], [[dof_Display3]]

INTERFACE
  MODULE SUBROUTINE dof_Display1(obj, msg, UnitNo)
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message to display first
    INTEGER(I4B), INTENT(IN), OPTIONAL :: UnitNo
    !! unit number to write to
  END SUBROUTINE dof_Display1
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE dof_Display1
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                          Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-29
! summary: Display a real vector with the layout given by a [[DOF_]]
!
! Displays the values of `Vec` for each physical variable and each
! degree of freedom, using the layout stored in `obj`.
!
! It first displays the content of `obj` with the title `DOF data : `.
! Then, for each physical variable, it writes the variable name and the
! values of each degree of freedom.
!
! @note
! The argument `msg` is not used. The title is always `DOF data : `.
! @endnote
!
! Examples
!
! - [test 2](|base|DOF/examples/Display_test_2.F90)
!
! See also: [[dof_Display1]], [[dof_Display3]]

INTERFACE
  MODULE SUBROUTINE dof_Display2(Vec, obj, msg, unitno)
    REAL(DFP), INTENT(IN) :: Vec(:)
    !! vector to display
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object describing the layout of `Vec`
    CHARACTER(*), INTENT(IN) :: msg
    !! message; currently ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to write to
  END SUBROUTINE dof_Display2
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE dof_Display2
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-29
! summary: Display a `RealVector_` with the layout given by a [[DOF_]]
!
! Displays the values of `Vec` for each physical variable and each
! degree of freedom, using the layout stored in `obj`.
!
! It passes `msg` to [[dof_Display2]], which ignores it.
! If `Vec` holds no values, it writes nothing, not even `msg`.
!
! Examples
!
! - [test 3](|base|DOF/examples/Display_test_3.F90)
!
! See also: [[dof_Display2]]

INTERFACE
  MODULE SUBROUTINE dof_Display3(Vec, obj, msg, unitno)
    CLASS(RealVector_), INTENT(IN) :: Vec
    !! vector to display
    CLASS(DOF_), INTENT(IN) :: obj
    !! degree of freedom object describing the layout of `Vec`
    CHARACTER(*), INTENT(IN) :: msg
    !! message; currently ignored
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number to write to
  END SUBROUTINE dof_Display3
END INTERFACE

INTERFACE Display
  MODULE PROCEDURE dof_Display3
END INTERFACE Display

END MODULE DOF_IOMethods
