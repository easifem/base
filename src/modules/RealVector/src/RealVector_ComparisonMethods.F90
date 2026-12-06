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

MODULE RealVector_ComparisonMethods
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: OPERATOR(.EQ.)

!----------------------------------------------------------------------------
!                                                                        EQ
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Checks if two real vectors are equal
!
! Returns `.TRUE.` if `obj` and `obj2` have the same size and all
! their values are equal within a tolerance.
! The `.APPROXEQ.` operator compares the values.
! Its tolerance is absolute: `math%zero`, about `3.3E-16` for `REAL64`.
! It does not scale with the size of the values.
!
! The result is `.TRUE.` if neither vector has values allocated.
! So `obj .EQ. obj` is `.TRUE.` for an unallocated `obj`.
! The result is `.FALSE.` if only one vector has values allocated.
! It is also `.FALSE.` if the sizes differ.
! Two vectors allocated with size zero are equal.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if the vectors are equal
!
! Examples
!
! - [test 1](|base|RealVector/examples/isEqual_test_1.F90)
! - [test 2](|base|RealVector/examples/isEqual_test_2.F90)

INTERFACE OPERATOR(.EQ.)
  MODULE PURE FUNCTION obj_isEqual(obj, obj2) RESULT(Ans)
    CLASS(RealVector_), INTENT(IN) :: obj
    !! first vector
    CLASS(RealVector_), INTENT(IN) :: obj2
    !! second vector
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if both vectors are equal
  END FUNCTION obj_isEqual
END INTERFACE OPERATOR(.EQ.)

END MODULE RealVector_ComparisonMethods
