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

MODULE RealVector_AppendMethods
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP

IMPLICIT NONE

PRIVATE
PUBLIC :: Append

!----------------------------------------------------------------------------
!                                                                     Append
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Appends one real value to a [[RealVector_]]
!
! Adds `VALUE` at the end of `obj%val`.
! The size of `obj%val` grows by one.
! If `obj%val` is not allocated, it becomes a vector holding `VALUE`.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Append_test_1.F90)

INTERFACE Append
  MODULE PURE SUBROUTINE obj_Append1(obj, VALUE)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector that receives the value
    REAL(DFP), INTENT(IN) :: VALUE
    !! value to append
  END SUBROUTINE obj_Append1
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                                     Append
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Appends a real array to a [[RealVector_]]
!
! Adds the entries of `VALUE` at the end of `obj%val`, in order.
! The size of `obj%val` grows by `SIZE(VALUE)`.
! If `obj%val` is not allocated, it becomes a copy of `VALUE`.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Append_test_2.F90)
!
! See also: [[RealVector_AppendMethods:obj_Append1]]

INTERFACE Append
  MODULE PURE SUBROUTINE obj_Append2(obj, VALUE)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector that receives the values
    REAL(DFP), INTENT(IN) :: VALUE(:)
    !! values to append
  END SUBROUTINE obj_Append2
END INTERFACE Append

!----------------------------------------------------------------------------
!                                                                     Append
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-02-28
! summary: Appends the values of another [[RealVector_]]
!
! Adds the entries of `anotherobj%val` at the end of `obj%val`.
! The size of `obj%val` grows by the size of `anotherobj%val`.
! The object `anotherobj` does not change.
! If `anotherobj%val` is not allocated, `obj` does not change.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Append_test_3.F90)
! - [test 4](|base|RealVector/examples/Append_test_4.F90)
!
! See also: [[RealVector_AppendMethods:obj_Append2]]

INTERFACE Append
  MODULE PURE SUBROUTINE obj_Append3(obj, anotherobj)
    CLASS(RealVector_), INTENT(INOUT) :: obj
    !! vector that receives the values
    CLASS(RealVector_), INTENT(IN) :: anotherobj
    !! vector whose values Append adds to obj
  END SUBROUTINE obj_Append3
END INTERFACE Append

END MODULE RealVector_AppendMethods
