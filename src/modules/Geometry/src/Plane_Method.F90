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

MODULE Plane_Method
USE GlobalData
IMPLICIT NONE

PRIVATE

PUBLIC :: plane_normal_line_exp_int_3d

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-28
! summary: Intersection of a plane and a line in 3D
!
! Finds where a line meets a plane in 3D.
! The plane is given by a point `pp` and a normal vector `normal`.
! The line is given by two distinct points `p1` and `p2`.
!
! The result `ival` tells the kind of intersection.
!
! - `ival = 0`: the line is parallel to the plane and does not touch it.
!   Every entry of `pint` is set to `HUGE`.
! - `ival = 1`: the line crosses the plane at one point.
!   `pint` holds that point.
! - `ival = 2`: the line lies in the plane.
!   `pint` is set to `p1`.
! - `ival = -1`: the input is degenerate, because `p1` and `p2`
!   coincide or `normal` is zero.
!   Every entry of `pint` is set to `HUGE`.
!
! `normal` can have any length.
!
! The tests for a parallel line and for a line in the plane allow for
! round-off.
!
! Changes:
!   - 2026-12-11: The tests for a parallel line allow for round-off
!
! Examples
!
! - [test 1](|base|Geometry/examples/plane_normal_line_exp_int_3d_test_1.F90)
! - [test 2](|base|Geometry/examples/plane_normal_line_exp_int_3d_test_2.F90)
! - [test 3](|base|Geometry/examples/plane_normal_line_exp_int_3d_test_3.F90)
! - [test 4](|base|Geometry/examples/plane_normal_line_exp_int_3d_test_4.F90)

INTERFACE
  MODULE PURE SUBROUTINE plane_normal_line_exp_int_3d(pp, normal, &
                                                      p1, p2, ival, pint)
    REAL(dfp), INTENT(in) :: pp(3)
    !! a point on the plane
    REAL(dfp), INTENT(in) :: normal(3)
    !! a normal vector of the plane, of any length
    REAL(dfp), INTENT(in) :: p1(3)
    !! first point on the line
    REAL(dfp), INTENT(in) :: p2(3)
    !! second point on the line, it must differ from `p1`
    INTEGER(i4b), INTENT(out) :: ival
    !! kind of intersection: 0 none, 1 single point, 2 line in plane,
    !! -1 degenerate input
    REAL(dfp), INTENT(out) :: pint(3)
    !! a common point of the plane and the line when `ival` is 1 or 2
  END SUBROUTINE
END INTERFACE

END MODULE Plane_Method
