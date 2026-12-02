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

MODULE RealVector_IOMethods
USE GlobalData, ONLY: I4B
USE BaseType, ONLY: RealVector_

IMPLICIT NONE

PRIVATE

PUBLIC :: Display

!----------------------------------------------------------------------------
!                                                                 Display@IO
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Display a `RealVector_` with a message, its size and values
!
! Writes the message `msg`, then the line `size: n`, then the values
! of `obj` in one column. It writes every value, however long the
! vector is.
!
! An empty vector shows size 0 and no values.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Display_test_1.F90)
! - [test 2](|base|RealVector/examples/Display_test_2.F90)
!   with an empty vector
!
! See also: [[RealVector_IOMethods:obj_display2]]

INTERFACE Display
  MODULE SUBROUTINE obj_display1(obj, msg, unitno)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! vector to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the size and the values
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: unitno
    !! unit number of the output; default is `stdout`
  END SUBROUTINE obj_display1
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                                Display@IO
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Display a vector of `RealVector_`
!
! Writes the message `msg` and the line `size : n`, where `n` is the
! number of items in `obj`.
! Then it displays each item `obj(j)` with the message `(j): `.
! It shows each item as [[RealVector_IOMethods:obj_display1]] does.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Display_test_1.F90)
! - [test 2](|base|RealVector/examples/Display_test_2.F90)
!   with an empty item
!
! See also: [[RealVector_IOMethods:obj_display1]]

INTERFACE Display
  MODULE SUBROUTINE obj_display2(obj, msg, unitno)
    CLASS(RealVector_), INTENT(IN) :: obj(:)
    !! vector of `RealVector_` to display
    CHARACTER(*), INTENT(IN) :: msg
    !! message written before the size and the items
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number of the output; default is `stdout`
  END SUBROUTINE obj_display2
END INTERFACE Display

END MODULE RealVector_IOMethods
