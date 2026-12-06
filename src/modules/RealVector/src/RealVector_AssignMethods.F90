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

MODULE RealVector_AssignMethods
USE BaseType, ONLY: RealVector_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: REAL32
USE GlobalData, ONLY: REAL64

IMPLICIT NONE

PRIVATE

PUBLIC :: ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Copies one `RealVector_` into another, `lhs = rhs`.
!
! Copies the values of `rhs` into `lhs`.
! The size of `lhs` becomes the size of `rhs`.
! `lhs` takes the total dimension of `rhs`.
! The copy is deep, so later changes to `lhs` do not change `rhs`.
! If `rhs%val` is not allocated, `lhs%val` becomes an allocated array
! of size 0.
!
! Examples
!
! - [test 1](|base|RealVector/examples/Assign_test_1.F90)
! - [test 9](|base|RealVector/examples/Assign_test_9.F90)
! - [test 10](|base|RealVector/examples/Assign_test_10.F90)
!
! See also: [[obj_assign2]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign1(lhs, rhs)
    CLASS(RealVector_), INTENT(INOUT) :: lhs
    !! vector that receives the values
    CLASS(RealVector_), INTENT(IN) :: rhs
    !! vector to copy from
  END SUBROUTINE obj_assign1
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Joins an array of `RealVector_` into one vector, `lhs = rhs`.
!
! Copies the values of all entries of `rhs` into `lhs`, in order.
! The size of `lhs` is the sum of the sizes of the entries.
! An entry whose `val` is not allocated counts as size 0 and adds
! nothing.
! It sets the total dimension of `lhs` to 1.
!
! Examples
!
! - [test 2](|base|RealVector/examples/Assign_test_2.F90)
! - [test 8](|base|RealVector/examples/Assign_test_8.F90)
!
! See also: [[obj_assign1]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign2(lhs, rhs)
    CLASS(RealVector_), INTENT(INOUT) :: lhs
    !! vector that receives the joined values
    CLASS(RealVector_), INTENT(IN) :: rhs(:)
    !! vectors to copy from, joined in array order
  END SUBROUTINE obj_assign2
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Copies a real array into a `RealVector_`, `lhs = rhs`.
!
! Copies the values of the real array `rhs` into `lhs`.
! The size of `lhs` becomes the size of `rhs`.
! It sets the total dimension of `lhs` to 1.
!
! `obj_assign3a` takes a single precision array.
! `obj_assign3b` takes a double precision array.
!
! Examples
!
! - [test 3](|base|RealVector/examples/Assign_test_3.F90)
!
! See also: [[obj_assign6]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign3a(lhs, rhs)
    CLASS(RealVector_), INTENT(INOUT) :: lhs
    !! vector that receives the values
    REAL(REAL32), INTENT(IN) :: rhs(:)
    !! single precision values to copy
  END SUBROUTINE obj_assign3a

  MODULE PURE SUBROUTINE obj_assign3b(lhs, rhs)
    CLASS(RealVector_), INTENT(INOUT) :: lhs
    !! vector that receives the values
    REAL(REAL64), INTENT(IN) :: rhs(:)
    !! double precision values to copy
  END SUBROUTINE obj_assign3b
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Copies a `RealVector_` into a real array, `lhs = rhs`.
!
! Copies the values of `rhs` into the allocatable real array `lhs`.
! The size of `lhs` becomes the size of `rhs`.
! A zero-size or unallocated `rhs%val` gives a zero-size `lhs`.
!
! `obj_assign4a` gives a single precision array.
! `obj_assign4b` gives a double precision array.
!
! Examples
!
! - [test 5](|base|RealVector/examples/Assign_test_5.F90)
! - [test 10](|base|RealVector/examples/Assign_test_10.F90)
!
! See also: [[obj_assign5a]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign4a(lhs, rhs)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: lhs(:)
    !! single precision array that receives the values
    CLASS(RealVector_), INTENT(IN) :: rhs
    !! vector to copy from
  END SUBROUTINE obj_assign4a

  MODULE PURE SUBROUTINE obj_assign4b(lhs, rhs)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: lhs(:)
    !! double precision array that receives the values
    CLASS(RealVector_), INTENT(IN) :: rhs
    !! vector to copy from
  END SUBROUTINE obj_assign4b
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Joins an array of `RealVector_` into a real array, `lhs = rhs`.
!
! Copies the values of all entries of `rhs` into the allocatable real
! array `lhs`, in order.
! The size of `lhs` is the sum of the sizes of the entries.
! An entry whose `val` is not allocated counts as size 0 and adds
! nothing.
!
! `obj_assign5a` gives a single precision array.
! `obj_assign5b` gives a double precision array.
!
! Examples
!
! - [test 6](|base|RealVector/examples/Assign_test_6.F90)
! - [test 10](|base|RealVector/examples/Assign_test_10.F90)
!
! See also: [[obj_assign4a]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign5a(lhs, rhs)
    REAL(REAL32), ALLOCATABLE, INTENT(INOUT) :: lhs(:)
    !! single precision array that receives the joined values
    CLASS(RealVector_), INTENT(IN) :: rhs(:)
    !! vectors to copy from, joined in array order
  END SUBROUTINE obj_assign5a

  MODULE PURE SUBROUTINE obj_assign5b(lhs, rhs)
    REAL(REAL64), ALLOCATABLE, INTENT(INOUT) :: lhs(:)
    !! double precision array that receives the joined values
    CLASS(RealVector_), INTENT(IN) :: rhs(:)
    !! vectors to copy from, joined in array order
  END SUBROUTINE obj_assign5b
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Copies an integer array into a `RealVector_`, `lhs = rhs`.
!
! Converts the values of the integer array `rhs` to real values.
! It then copies them into `lhs`.
! The size of `lhs` becomes the size of `rhs`.
! It sets the total dimension of `lhs` to 1.
!
! Examples
!
! - [test 4](|base|RealVector/examples/Assign_test_4.F90)
!
! See also: [[obj_assign3a]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign6(lhs, rhs)
    CLASS(RealVector_), INTENT(INOUT) :: lhs
    !! vector that receives the converted values
    INTEGER(I4B), INTENT(IN) :: rhs(:)
    !! integer values to convert and copy
  END SUBROUTINE obj_assign6
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Copies a `RealVector_` into an integer array, `lhs = rhs`.
!
! Converts the values of `rhs` to integers.
! It then copies them into the allocatable integer array `lhs`.
! The conversion truncates toward zero, so `-2.7` becomes `-2`.
! The size of `lhs` becomes the size of `rhs`.
! An unallocated `rhs%val` gives a zero-size `lhs`.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Assign_test_7.F90)
! - [test 10](|base|RealVector/examples/Assign_test_10.F90)
!
! See also: [[obj_assign4b]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign7(lhs, rhs)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: lhs(:)
    !! integer array that receives the converted values
    CLASS(RealVector_), INTENT(IN) :: rhs
    !! vector to convert and copy
  END SUBROUTINE obj_assign7
END INTERFACE ASSIGNMENT(=)

!----------------------------------------------------------------------------
!                                                         Assign@Constructor
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Joins an array of `RealVector_` into an integer array.
!
! Joins the values of all entries of `rhs`, in order.
! It converts the joined values to integers.
! It then copies them into the allocatable integer array `lhs`.
! The conversion truncates toward zero, so `-2.7` becomes `-2`.
! The size of `lhs` is the sum of the sizes of the entries.
! An entry whose `val` is not allocated adds nothing.
!
! Examples
!
! - [test 7](|base|RealVector/examples/Assign_test_7.F90)
! - [test 10](|base|RealVector/examples/Assign_test_10.F90)
!
! See also: [[obj_assign7]]

INTERFACE ASSIGNMENT(=)
  MODULE PURE SUBROUTINE obj_assign8(lhs, rhs)
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: lhs(:)
    !! integer array that receives the converted values
    CLASS(RealVector_), INTENT(IN) :: rhs(:)
    !! vectors to convert and copy, joined in array order
  END SUBROUTINE obj_assign8
END INTERFACE ASSIGNMENT(=)

END MODULE RealVector_AssignMethods
