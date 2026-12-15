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

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps between reference elements and physical elements.
!
! This module maps points between reference elements. It also maps
! points from a reference element to a physical element. Other routines
! give barycentric coordinates and the Jacobian of these maps.
!
! Points use the xij format. Column `xin(:, j)` holds the coordinates of
! point `j`. The coordinates are in the first rows of `xin`. The routines
! ignore any other row, such as the weights of a quadrature rule.
! `SIZE(xin, 2)` is the number of points.
!
! The reference elements have these vertices.
!
! - unit line: [0, 1]
! - biunit line: [-1, 1]
! - unit triangle: (0,0), (1,0), (0,1)
! - biunit triangle: (-1,-1), (1,-1), (-1,1)
! - unit quadrangle: (0,0), (1,0), (1,1), (0,1)
! - biunit quadrangle: (-1,-1), (1,-1), (1,1), (-1,1)
! - unit tetrahedron: (0,0,0), (1,0,0), (0,1,0), (0,0,1)
! - biunit tetrahedron: (-1,-1,-1), (1,-1,-1), (-1,1,-1), (-1,-1,1)
! - unit hexahedron: [0,1]^3
! - biunit hexahedron: [-1,1]^3
!
! Vertices 1 to 4 of a hexahedron form the bottom face, in the order of
! the quadrangle. Vertices 5 to 8 form the top face in the same order.
!
! A routine whose name ends with an underscore writes into `ans` and does
! not allocate. Most of them return the size of the block they write, in
! `tsize` or in `nrow` and `ncol`.
!
! @note
! `ans` must be large enough. The routines do not check this.
! @endnote

MODULE MappingUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
IMPLICIT NONE
PRIVATE

PUBLIC :: FromBiunitLine2Segment
PUBLIC :: FromBiunitLine2Segment_
PUBLIC :: FromBiUnitLine2UnitLine
PUBLIC :: FromBiUnitLine2UnitLine_

PUBLIC :: FromSegment2BiunitLine
PUBLIC :: FromSegment2BiunitLine_

PUBLIC :: FromUnitLine2BiUnitLine
PUBLIC :: FromUnitLine2BiUnitLine_

PUBLIC :: FromLine2Line_

PUBLIC :: FromBiUnitQuadrangle2Quadrangle
PUBLIC :: FromBiUnitQuadrangle2Quadrangle_

PUBLIC :: FromBiUnitQuadrangle2UnitQuadrangle
PUBLIC :: FromBiUnitQuadrangle2UnitQuadrangle_
PUBLIC :: FromUnitQuadrangle2BiUnitQuadrangle
PUBLIC :: FromUnitQuadrangle2BiUnitQuadrangle_
PUBLIC :: FromBiUnitHexahedron2Hexahedron_
PUBLIC :: FromBiUnitHexahedron2UnitHexahedron_
PUBLIC :: FromUnitHexahedron2BiUnitHexahedron_

PUBLIC :: FromBiUnitHexahedron2Hexahedron
PUBLIC :: FromBiUnitHexahedron2UnitHexahedron
PUBLIC :: FromUnitHexahedron2BiUnitHexahedron

PUBLIC :: FromBiUnitTriangle2BiUnitSqr
PUBLIC :: FromBiUnitTriangle2BiUnitQuadrangle

PUBLIC :: FromBiUnitSqr2BiUnitTriangle
PUBLIC :: FromBiUnitQuadrangle2BiUnitTriangle

PUBLIC :: FromUnitTriangle2BiUnitSqr
PUBLIC :: FromUnitTriangle2BiUnitQuadrangle

PUBLIC :: FromBiUnitSqr2UnitTriangle
PUBLIC :: FromBiUnitQuadrangle2UnitTriangle

PUBLIC :: FromTriangle2Square_
PUBLIC :: FromSquare2Triangle_

PUBLIC :: FromUnitTriangle2Triangle
PUBLIC :: FromUnitTriangle2Triangle_

PUBLIC :: BarycentricCoordUnitTriangle
!! This is function
PUBLIC :: BarycentricCoordBiUnitTriangle
!! This is function
PUBLIC :: BarycentricCoordTriangle
!! This is function
PUBLIC :: BarycentricCoordTriangle_
!! This is a subroutine without allocation

PUBLIC :: FromBiUnitTriangle2UnitTriangle
PUBLIC :: FromUnitTriangle2BiUnitTriangle

PUBLIC :: FromTriangle2Triangle_

PUBLIC :: FromUnitTetrahedron2BiUnitTetrahedron
PUBLIC :: FromUnitTetrahedron2BiUnitTetrahedron_

PUBLIC :: FromBiUnitTetrahedron2UnitTetrahedron
PUBLIC :: FromBiUnitTetrahedron2UnitTetrahedron_
PUBLIC :: FromUnitTetrahedron2Tetrahedron
PUBLIC :: FromUnitTetrahedron2Tetrahedron_
PUBLIC :: FromBiUnitTetrahedron2Tetrahedron
PUBLIC :: FromBiUnitTetrahedron2Tetrahedron_
PUBLIC :: BarycentricCoordUnitTetrahedron
PUBLIC :: BarycentricCoordUnitTetrahedron_
PUBLIC :: BarycentricCoordBiUnitTetrahedron
PUBLIC :: BarycentricCoordBiUnitTetrahedron_
PUBLIC :: BarycentricCoordTetrahedron
PUBLIC :: BarycentricCoordTetrahedron_
PUBLIC :: FromBiUnitTetrahedron2BiUnitHexahedron
PUBLIC :: FromBiUnitTetrahedron2BiUnitHexahedron_

PUBLIC :: FromBiUnitHexahedron2BiUnitTetrahedron
PUBLIC :: FromBiUnitHexahedron2BiUnitTetrahedron_

PUBLIC :: FromUnitTetrahedron2BiUnitHexahedron
PUBLIC :: FromUnitTetrahedron2BiUnitHexahedron_

PUBLIC :: FromBiUnitHexahedron2UnitTetrahedron
PUBLIC :: FromBiUnitHexahedron2UnitTetrahedron_

PUBLIC :: JacobianLine
PUBLIC :: JacobianTriangle
PUBLIC :: JacobianQuadrangle
PUBLIC :: JacobianHexahedron
PUBLIC :: JacobianTetrahedron

!----------------------------------------------------------------------------
!                                                     FromBiunitLine2Segment
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit line to the segment [x1, x2].
!
! Maps points of the biunit line `[-1, 1]` to the segment `[x1, x2]`
! of the real line.
!
! The map is linear. The point -1 goes to `x1` and the point 1 goes to
! `x2`. If `x1 > x2`, the segment runs backward.
!
! Returns:
!   ans : REAL(DFP), rank 1 - mapped coordinates,
!     `SIZE(ans) = SIZE(xin)`
!
! Formula:
!   $$ ans_i = \frac{x_1 + x_2}{2} + \frac{x_2 - x_1}{2}\,xin_i $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiunitLine2Segment_test_1.F90)
!
! See also: [[FromBiunitLine2Segment_]], [[FromSegment2BiunitLine]]

INTERFACE FromBiunitLine2Segment
  MODULE PURE FUNCTION FromBiunitLine2Segment1(xin, x1, x2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in [-1, 1]
    REAL(DFP), INTENT(IN) :: x1
    !! first end point of the segment
    REAL(DFP), INTENT(IN) :: x2
    !! second end point of the segment
    REAL(DFP) :: ans(SIZE(xin))
    !! mapped coordinates in the segment
  END FUNCTION FromBiunitLine2Segment1
END INTERFACE FromBiunitLine2Segment

!----------------------------------------------------------------------------
!                                                     FromSegment2BiunitLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the segment [x1, x2] to the biunit line.
!
! Maps points of the segment `[x1, x2]` to the biunit line `[-1, 1]`.
! This is the inverse of [[FromBiunitLine2Segment]].
!
! @note
! `x1` and `x2` must differ. The routine does not check this.
! @endnote
!
! Returns:
!   ans : REAL(DFP), rank 1 - mapped coordinates in [-1, 1],
!     `SIZE(ans) = SIZE(xin)`
!
! Formula:
!   $$ ans_i = \frac{2 xin_i - (x_1 + x_2)}{x_2 - x_1} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromSegment2BiunitLine_test_1.F90)
!
! See also: [[FromSegment2BiunitLine_]]

INTERFACE FromSegment2BiunitLine
  MODULE PURE FUNCTION FromSegment2BiunitLine1(xin, x1, x2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in the segment `[x1, x2]`
    REAL(DFP), INTENT(IN) :: x1
    !! first end point of the segment
    REAL(DFP), INTENT(IN) :: x2
    !! second end point of the segment
    REAL(DFP) :: ans(SIZE(xin))
    !! mapped coordinates in [-1, 1]
  END FUNCTION FromSegment2BiunitLine1
END INTERFACE FromSegment2BiunitLine

!----------------------------------------------------------------------------
!                                                    FromBiunitLine2Segment_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-26
! summary: Maps the biunit line to [x1, x2] without allocation.
!
! Maps points of the biunit line `[-1, 1]` to the segment `[x1, x2]`.
! The result goes into a preallocated array. The routine allocates no memory.
!
! The routine writes `ans(1:tsize)`, with `tsize = SIZE(xin)`. Other
! entries of `ans` stay unchanged.
!
! Formula:
!   $$ ans_i = \frac{x_1 + x_2}{2} + \frac{x_2 - x_1}{2}\,xin_i $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiunitLine2Segment__test_1.F90)
!
! See also: [[FromBiunitLine2Segment]]

INTERFACE FromBiunitLine2Segment_
  MODULE PURE SUBROUTINE FromBiunitLine2Segment1_(xin, x1, x2, ans, tsize)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in [-1, 1]
    REAL(DFP), INTENT(IN) :: x1
    !! first end point of the segment
    REAL(DFP), INTENT(IN) :: x2
    !! second end point of the segment
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! mapped coordinates in the segment, `SIZE(ans) >= SIZE(xin)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `SIZE(xin)`
  END SUBROUTINE FromBiunitLine2Segment1_
END INTERFACE FromBiunitLine2Segment_

!----------------------------------------------------------------------------
!                                                    FromSegment2BiunitLine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-08-27
! summary: Maps [x1, x2] to the biunit line without allocation.
!
! Maps points of the segment `[x1, x2]` to the biunit line `[-1, 1]`.
! The result goes into a preallocated array. The routine allocates no memory.
!
! The routine writes `ans(1:tsize)`, with `tsize = SIZE(xin)`. Other
! entries of `ans` stay unchanged.
!
! @note
! `x1` and `x2` must differ. The routine does not check this.
! @endnote
!
! Formula:
!   $$ ans_i = \frac{2 xin_i - (x_1 + x_2)}{x_2 - x_1} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromSegment2BiunitLine__test_1.F90)
!
! See also: [[FromSegment2BiunitLine]]

INTERFACE FromSegment2BiunitLine_
  MODULE PURE SUBROUTINE FromSegment2BiunitLine1_(xin, x1, x2, ans, tsize)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in the segment `[x1, x2]`
    REAL(DFP), INTENT(IN) :: x1
    !! first end point of the segment
    REAL(DFP), INTENT(IN) :: x2
    !! second end point of the segment
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! mapped coordinates in [-1, 1], `SIZE(ans) >= SIZE(xin)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `SIZE(xin)`
  END SUBROUTINE FromSegment2BiunitLine1_
END INTERFACE FromSegment2BiunitLine_

!----------------------------------------------------------------------------
!                                                     FromBiunitLine2Segment
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit line to a segment in space.
!
! Maps points of the biunit line to a segment in space.
! The segment runs from `x1` to `x2` in `nsd`-dimensional space, with
! `nsd = SIZE(x1)`.
!
! The map is linear. The point -1 goes to `x1` and the point 1 goes
! to `x2`. Column `i` of the result is the image of `xin(i)`.
!
! Returns:
!   ans : REAL(DFP), rank 2 - mapped points in xij format,
!     `SHAPE(ans) = [SIZE(x1), SIZE(xin)]`
!
! Formula:
!   $$ ans_{:,i} = \frac{x_1 + x_2}{2} + \frac{x_2 - x_1}{2}\,xin_i $$
!
! Examples
!
! - [test 2](|base|MappingUtility/examples/FromBiunitLine2Segment_test_2.F90)
!
! See also: [[FromBiunitLine2Segment_]]

INTERFACE FromBiunitLine2Segment
  MODULE PURE FUNCTION FromBiunitLine2Segment2(xin, x1, x2) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in [-1, 1], `SIZE(xin) = n`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! first end point of the segment, `SIZE(x1) = nsd`
    REAL(DFP), INTENT(IN) :: x2(:)
    !! second end point of the segment, `SIZE(x2) = nsd`
    REAL(DFP) :: ans(SIZE(x1), SIZE(xin))
    !! mapped points in xij format, column `i` is the image of `xin(i)`
  END FUNCTION FromBiunitLine2Segment2
END INTERFACE FromBiunitLine2Segment

!----------------------------------------------------------------------------
!                                                     FromBiunitLine2Segment
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps the biunit line to a segment in space, no allocation.
!
! Maps points of the biunit line to a segment in space.
! The result goes into a preallocated array. The routine allocates no memory.
!
! The routine writes `ans(1:nrow, 1:ncol)`, with `nrow = SIZE(x1)` and
! `ncol = SIZE(xin)`. Other entries of `ans` stay unchanged.
!
! Formula:
!   $$ ans_{:,i} = \frac{x_1 + x_2}{2} + \frac{x_2 - x_1}{2}\,xin_i $$
!
! Examples
!
! - [test 2](|base|MappingUtility/examples/FromBiunitLine2Segment__test_2.F90)
!
! See also: [[FromBiunitLine2Segment]]

INTERFACE FromBiunitLine2Segment_
  MODULE PURE SUBROUTINE FromBiunitLine2Segment2_(xin, x1, x2, ans, nrow, &
                                                  ncol)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in [-1, 1], `SIZE(xin) = n`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! first end point of the segment, `SIZE(x1) = nsd`
    REAL(DFP), INTENT(IN) :: x2(:)
    !! second end point of the segment, `SIZE(x2) = nsd`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! mapped points in xij format, column `i` is the image of `xin(i)`
    !! `SIZE(ans, 1) >= nsd` and `SIZE(ans, 2) >= n`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, `SIZE(x1)`
    !! `ncol` is the number of columns written, `SIZE(xin)`
  END SUBROUTINE FromBiunitLine2Segment2_
END INTERFACE FromBiunitLine2Segment_

!----------------------------------------------------------------------------
!                                                 FromUnitTriangle2Triangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the unit triangle to a triangle.
!
! Maps points of the unit triangle to a triangle with vertices `x1`,
! `x2` and `x3`.
!
! The map is affine. Vertex k of the unit triangle goes to `xk`. The
! target triangle can lie in 2D or 3D space, with `nsd = SIZE(x1)`.
!
! Returns:
!   ans : REAL(DFP), rank 2 - mapped points, `SHAPE(ans) = [nsd, N]`
!
! Formula:
!   $$ x = x_1 + (x_2 - x_1)\,\xi + (x_3 - x_1)\,\eta $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTriangle2Triangle_test_1.F90)
!
! See also: [[FromUnitTriangle2Triangle_]]

INTERFACE FromUnitTriangle2Triangle
  MODULE PURE FUNCTION FromUnitTriangle2Triangle1(xin, x1, x2, x3) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit triangle with vertices (0,0), (1,0), (0,1)
    !! `SHAPE(xin) = [2, N]`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! vertex 1 of the target triangle, `SIZE(x1) = nsd`
    REAL(DFP), INTENT(IN) :: x2(:)
    !! vertex 2 of the target triangle, `SIZE(x2) = nsd`
    REAL(DFP), INTENT(IN) :: x3(:)
    !! vertex 3 of the target triangle, `SIZE(x3) = nsd`
    REAL(DFP) :: ans(SIZE(x1), SIZE(xin, 2))
    !! mapped points, `SHAPE(ans) = [nsd, N]`
  END FUNCTION FromUnitTriangle2Triangle1
END INTERFACE FromUnitTriangle2Triangle

!----------------------------------------------------------------------------
!                                                FromUnitTriangle2Triangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-26
! summary: Maps the unit triangle to a triangle without allocation.
!
! Maps points of the unit triangle to a triangle with vertices `x1`,
! `x2` and `x3`.
! The result goes into a preallocated array. The routine allocates no memory.
!
! The routine writes `ans(1:nrow, 1:ncol)`, with `nrow = SIZE(x1)` and
! `ncol = SIZE(xin, 2)`. Other entries of `ans` stay unchanged.
!
! @note
! Pass a copy of the points if `xin` is a part of `ans`. The routine
! reads each point before it writes the point. But the Fortran standard
! does not allow the two arguments to share memory.
! @endnote
!
! Formula:
!   $$ x = x_1 + (x_2 - x_1)\,\xi + (x_3 - x_1)\,\eta $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTriangle2Triangle__test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromUnitTriangle2Triangle__test_2.F90)
!   `xin` and `ans` share memory
!
! See also: [[FromUnitTriangle2Triangle]]

INTERFACE FromUnitTriangle2Triangle_
  MODULE PURE SUBROUTINE FromUnitTriangle2Triangle1_(xin, x1, x2, x3, ans, &
                                                     nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit triangle with vertices (0,0), (1,0), (0,1)
    !! `SHAPE(xin) = [2, N]`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! vertex 1 of the target triangle, `SIZE(x1) = nsd`
    REAL(DFP), INTENT(IN) :: x2(:)
    !! vertex 2 of the target triangle, `SIZE(x2) = nsd`
    REAL(DFP), INTENT(IN) :: x3(:)
    !! vertex 3 of the target triangle, `SIZE(x3) = nsd`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! mapped points
    !! `SIZE(ans, 1) >= nsd` and `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, `SIZE(x1)`
    !! `ncol` is the number of columns written, `SIZE(xin, 2)`
  END SUBROUTINE FromUnitTriangle2Triangle1_
END INTERFACE FromUnitTriangle2Triangle_

!----------------------------------------------------------------------------
!                                       FromBiUnitQuadrangle2UnitQuadrangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit to the unit quadrangle.
!
! Maps points of the biunit quadrangle `[-1, 1]^2` to the unit
! quadrangle `[0, 1]^2`.
!
! The map sends each coordinate `x` to `(1 + x) / 2`, independently.
!
! Changes:
!   - 2026-12-12: `ans` has 2 rows, also if `xin` has more
!
! Returns:
!   ans : REAL(DFP), rank 2 - mapped points, `SHAPE(ans) = [2, N]`
!
! Formula:
!   $$ ans_{ij} = \frac{1 + xin_{ij}}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitQuadrangle2UnitQuadrangle_test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromBiUnitQuadrangle2UnitQuadrangle_test_2.F90)
!   `xin` has an extra row
!
! See also: [[FromBiUnitQuadrangle2UnitQuadrangle_]]

INTERFACE FromBiUnitQuadrangle2UnitQuadrangle
  MODULE PURE FUNCTION FromBiUnitQuadrangle2UnitQuadrangle1(xin) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit quadrangle, `SHAPE(xin) = [2, N]`
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! mapped points in the unit quadrangle
    !! `SHAPE(ans) = [2, N]`
  END FUNCTION FromBiUnitQuadrangle2UnitQuadrangle1
END INTERFACE FromBiUnitQuadrangle2UnitQuadrangle

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-08
! summary: Biunit to unit quadrangle without allocation.
!
! Maps points of the biunit quadrangle to the unit quadrangle.
! The result goes into a preallocated array. The routine allocates no memory.
!
! The routine writes `ans(1:nrow, 1:ncol)`, with `nrow = 2` and
! `ncol = SIZE(xin, 2)`. Other entries of `ans` stay unchanged.
!
! Formula:
!   $$ ans_{ij} = \frac{1 + xin_{ij}}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitQuadrangle2UnitQuadrangle__test_1.F90)
!
! See also: [[FromBiUnitQuadrangle2UnitQuadrangle]]

INTERFACE FromBiUnitQuadrangle2UnitQuadrangle_
  MODULE PURE SUBROUTINE FromBiUnitQuadrangle2UnitQuadrangle1_(xin, ans, &
                                                               nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit quadrangle, `SHAPE(xin) = [2, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! mapped points in the unit quadrangle
    !! `SIZE(ans, 1) >= 2` and `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, 2
    !! `ncol` is the number of columns written, `SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitQuadrangle2UnitQuadrangle1_
END INTERFACE FromBiUnitQuadrangle2UnitQuadrangle_

!----------------------------------------------------------------------------
!                                        FromUnitQuadrangle2BiUnitQuadrangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the unit to the biunit quadrangle.
!
! Maps the points `xin` of the unit quadrangle [0,1]^2 to the biunit
! quadrangle [-1,1]^2. This is the inverse of
! [[FromBiUnitQuadrangle2UnitQuadrangle]].
!
! Changes:
!   - 2026-12-12: `ans` has 2 rows, also if `xin` has more
!
! Returns:
!   ans : REAL(DFP) - points in the biunit quadrangle,
!     `SHAPE(ans) = [2, N]`
!
! Formula:
!   $$ ans_{ij} = 2 x_{ij} - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitQuadrangle2BiUnitQuadrangle_test_1.F90)
!
! See also: [[FromUnitQuadrangle2BiUnitQuadrangle_]]

INTERFACE FromUnitQuadrangle2BiUnitQuadrangle
  MODULE PURE FUNCTION FromUnitQuadrangle2BiUnitQuadrangle1(xin) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit quadrangle, `SHAPE(xin) = [2, N]`
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! points in the biunit quadrangle, `SHAPE(ans) = [2, N]`
  END FUNCTION FromUnitQuadrangle2BiUnitQuadrangle1
END INTERFACE FromUnitQuadrangle2BiUnitQuadrangle

!----------------------------------------------------------------------------
!                                       FromUnitQuadrangle2BiUnitQuadrangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Unit to biunit quadrangle without allocation.
!
! Maps points of the unit quadrangle to the biunit quadrangle.
! The result goes into a preallocated array. The routine allocates no memory.
!
! The routine writes `ans(1:nrow, 1:ncol)`, with `nrow = 2` and
! `ncol = SIZE(xin, 2)`. Other entries of `ans` stay unchanged.
!
! Formula:
!   $$ ans_{ij} = 2 x_{ij} - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitQuadrangle2BiUnitQuadrangle__test_1.F90)
!
! See also: [[FromUnitQuadrangle2BiUnitQuadrangle]]

INTERFACE FromUnitQuadrangle2BiUnitQuadrangle_
  MODULE PURE SUBROUTINE FromUnitQuadrangle2BiUnitQuadrangle1_(xin, ans, &
                                                               nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit quadrangle, `SHAPE(xin) = [2, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the biunit quadrangle
    !! `SIZE(ans, 1) >= 2` and `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow` is the number of rows written, 2
    !! `ncol` is the number of columns written, `SIZE(xin, 2)`
  END SUBROUTINE FromUnitQuadrangle2BiUnitQuadrangle1_
END INTERFACE FromUnitQuadrangle2BiUnitQuadrangle_

!----------------------------------------------------------------------------
!                                            FromBiUnitQuadrangle2Quadrangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit quadrangle to a quadrangle.
!
! Maps the points `xin` of the biunit quadrangle [-1,1]^2 to the
! quadrangle with vertices `x1` to `x4`. The map is bilinear.
!
! Vertex `k` of the biunit quadrangle goes to `xk`. The centre goes to
! the average of the four vertices. Give the vertices in cyclic order.
! The quadrangle can lie in 2D or 3D space, with `nsd = SIZE(x1)`.
!
! Returns:
!   ans : REAL(DFP) - mapped points, `SHAPE(ans) = [nsd, N]`
!
! Formula:
!   $$ \mathbf{x} = \sum_{k=1}^{4} N_k \mathbf{x}_k $$
!   $$ N_k = \frac{1}{4}(1 + \xi_k \xi)(1 + \eta_k \eta) $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitQuadrangle2Quadrangle_test_1.F90)
!
! See also: [[FromBiUnitQuadrangle2Quadrangle_]]

INTERFACE FromBiUnitQuadrangle2Quadrangle
  MODULE PURE FUNCTION FromBiUnitQuadrangle2Quadrangle1(xin, x1, x2, x3, x4) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit quadrangle, `SHAPE(xin) = [2, N]`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! vertex x1 of physical domain, size(x1) = nsd
    REAL(DFP), INTENT(IN) :: x2(:)
    !! vertex x2 of physical domain, size(x2) = nsd
    REAL(DFP), INTENT(IN) :: x3(:)
    !! vertex x3 of physical domain, size(x3) = nsd
    REAL(DFP), INTENT(IN) :: x4(:)
    !! vertex x4 of physical domain, size(x4) = nsd
    REAL(DFP) :: ans(SIZE(x1), SIZE(xin, 2))
    !! mapped points, `SHAPE(ans) = [nsd, N]`
  END FUNCTION FromBiUnitQuadrangle2Quadrangle1
END INTERFACE FromBiUnitQuadrangle2Quadrangle

!----------------------------------------------------------------------------
!                                            FromBiUnitQuadrangle2Quadrangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Biunit quadrangle to a quadrangle without allocation.
!
! Maps points of the biunit quadrangle [-1,1]^2 to the quadrangle with
! vertices `x1` to `x4`. It gives the same result as
! [[FromBiUnitQuadrangle2Quadrangle]].
! It writes the result into the preallocated array `ans`.
!
! The routine writes `ans(1:nrow, 1:ncol)`. It does not change other
! entries of `ans`.
!
! Formula:
!   $$ \mathbf{x} = \sum_{k=1}^{4} N_k \mathbf{x}_k $$
!   $$ N_k = \frac{1}{4}(1 + \xi_k \xi)(1 + \eta_k \eta) $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitQuadrangle2Quadrangle__test_1.F90)
!
! See also: [[FromBiUnitQuadrangle2Quadrangle]]

INTERFACE FromBiUnitQuadrangle2Quadrangle_
  MODULE PURE SUBROUTINE FromBiUnitQuadrangle2Quadrangle1_(xin, x1, x2, x3, &
                                                          x4, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit quadrangle, `SHAPE(xin) = [2, N]`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! vertex x1 of physical domain, size(x1) = nsd
    REAL(DFP), INTENT(IN) :: x2(:)
    !! vertex x2 of physical domain, size(x2) = nsd
    REAL(DFP), INTENT(IN) :: x3(:)
    !! vertex x3 of physical domain, size(x3) = nsd
    REAL(DFP), INTENT(IN) :: x4(:)
    !! vertex x4 of physical domain, size(x4) = nsd
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! mapped points, `SIZE(ans, 1) >= nsd`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written in `ans`, `nrow = SIZE(x1)`
    !! number of columns written in `ans`, `ncol = SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitQuadrangle2Quadrangle1_
END INTERFACE FromBiUnitQuadrangle2Quadrangle_

!----------------------------------------------------------------------------
!                                            FromBiUnitHexahedron2Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit hexahedron to a hexahedron.
!
! Maps the points `xin` of the biunit hexahedron [-1,1]^3 to the
! hexahedron with vertices `x1` to `x8`. The map is trilinear.
!
! Vertex `k` of the biunit hexahedron goes to `xk`. Vertices 1 to 4 form
! the bottom face. Vertices 5 to 8 form the top face in the same order.
! The hexahedron can lie in 2D or 3D space, with `nsd = SIZE(x1)`.
!
! Returns:
!   ans : REAL(DFP) - mapped points, `SHAPE(ans) = [nsd, N]`
!
! Formula:
!   $$ \mathbf{x} = \sum_{k=1}^{8} N_k \mathbf{x}_k $$
!   $$ N_k = \frac{1}{8}(1 + \xi_k \xi)(1 + \eta_k \eta)
!      (1 + \zeta_k \zeta) $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2Hexahedron_test_1.F90)
!
! See also: [[FromBiUnitHexahedron2Hexahedron_]]

INTERFACE FromBiUnitHexahedron2Hexahedron
  MODULE PURE FUNCTION FromBiUnitHexahedron2Hexahedron1(xin, &
    & x1, x2, x3, x4, x5, x6, x7, x8) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! vertex x1 of physical domain, size(x1) = nsd
    REAL(DFP), INTENT(IN) :: x2(:)
    !! vertex x2 of physical domain, size(x2) = nsd
    REAL(DFP), INTENT(IN) :: x3(:)
    !! vertex x3 of physical domain, size(x3) = nsd
    REAL(DFP), INTENT(IN) :: x4(:)
    !! vertex x4 of physical domain, size(x4) = nsd
    REAL(DFP), INTENT(IN) :: x5(:)
    !! vertex x5 of physical domain, size(x5) = nsd
    REAL(DFP), INTENT(IN) :: x6(:)
    !! vertex x6 of physical domain, size(x6) = nsd
    REAL(DFP), INTENT(IN) :: x7(:)
    !! vertex x7 of physical domain, size(x7) = nsd
    REAL(DFP), INTENT(IN) :: x8(:)
    !! vertex x8 of physical domain, size(x8) = nsd
    REAL(DFP) :: ans(SIZE(x1), SIZE(xin, 2))
    !! mapped points, `SHAPE(ans) = [nsd, N]`
  END FUNCTION FromBiUnitHexahedron2Hexahedron1
END INTERFACE FromBiUnitHexahedron2Hexahedron

!----------------------------------------------------------------------------
!                                           FromBiUnitHexahedron2Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-09
! summary: Biunit hexahedron to a hexahedron without allocation.
!
! Maps points of the biunit hexahedron [-1,1]^3 to the hexahedron with
! vertices `x1` to `x8`. It gives the same result as
! [[FromBiUnitHexahedron2Hexahedron]].
! It writes the result into the preallocated array `ans`.
!
! The routine writes `ans(1:nrow, 1:ncol)`. It does not change other
! entries of `ans`.
!
! Formula:
!   $$ \mathbf{x} = \sum_{k=1}^{8} N_k \mathbf{x}_k $$
!   $$ N_k = \frac{1}{8}(1 + \xi_k \xi)(1 + \eta_k \eta)
!      (1 + \zeta_k \zeta) $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2Hexahedron__test_1.F90)
!
! See also: [[FromBiUnitHexahedron2Hexahedron]]

INTERFACE FromBiUnitHexahedron2Hexahedron_
  MODULE PURE SUBROUTINE FromBiUnitHexahedron2Hexahedron1_(xin, x1, x2, x3, &
                                          x4, x5, x6, x7, x8, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(IN) :: x1(:)
    !! vertex x1 of physical domain, size(x1) = nsd
    REAL(DFP), INTENT(IN) :: x2(:)
    !! vertex x2 of physical domain, size(x2) = nsd
    REAL(DFP), INTENT(IN) :: x3(:)
    !! vertex x3 of physical domain, size(x3) = nsd
    REAL(DFP), INTENT(IN) :: x4(:)
    !! vertex x4 of physical domain, size(x4) = nsd
    REAL(DFP), INTENT(IN) :: x5(:)
    !! vertex x5 of physical domain, size(x5) = nsd
    REAL(DFP), INTENT(IN) :: x6(:)
    !! vertex x6 of physical domain, size(x6) = nsd
    REAL(DFP), INTENT(IN) :: x7(:)
    !! vertex x7 of physical domain, size(x7) = nsd
    REAL(DFP), INTENT(IN) :: x8(:)
    !! vertex x8 of physical domain, size(x8) = nsd
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! mapped points, `SIZE(ans, 1) >= nsd`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written in `ans`, `nrow = SIZE(x1)`
    !! number of columns written in `ans`, `ncol = SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitHexahedron2Hexahedron1_
END INTERFACE FromBiUnitHexahedron2Hexahedron_

!----------------------------------------------------------------------------
!                                       FromBiUnitHexahedron2UnitHexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit to the unit hexahedron.
!
! Maps the points `xin` of the biunit hexahedron [-1,1]^3 to the unit
! hexahedron [0,1]^3.
!
! Changes:
!   - 2026-12-12: `ans` has 3 rows, also if `xin` has more
!
! Returns:
!   ans : REAL(DFP) - points in the unit hexahedron,
!     `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$ ans_{ij} = \frac{1 + x_{ij}}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2UnitHexahedron_test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromBiUnitHexahedron2UnitHexahedron_test_2.F90)
!   `xin` has an extra row
!
! See also: [[FromBiUnitHexahedron2UnitHexahedron_]],
! [[FromUnitHexahedron2BiUnitHexahedron]]

INTERFACE FromBiUnitHexahedron2UnitHexahedron
  MODULE PURE FUNCTION FromBiUnitHexahedron2UnitHexahedron1(xin) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! points in the unit hexahedron, `SHAPE(ans) = [3, N]`
  END FUNCTION FromBiUnitHexahedron2UnitHexahedron1
END INTERFACE FromBiUnitHexahedron2UnitHexahedron

!----------------------------------------------------------------------------
!                                       FromBiUnitHexahedron2UnitHexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-09
! summary: Biunit to unit hexahedron without allocation.
!
! Maps points of the biunit hexahedron [-1,1]^3 to the unit hexahedron
! [0,1]^3. It gives the same result as
! [[FromBiUnitHexahedron2UnitHexahedron]].
! It writes the result into the preallocated array `ans`.
!
! The routine writes `ans(1:nrow, 1:ncol)`. It does not change other
! entries of `ans`.
!
! Formula:
!   $$ ans_{ij} = \frac{1 + x_{ij}}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2UnitHexahedron__test_1.F90)
!
! See also: [[FromBiUnitHexahedron2UnitHexahedron]]

INTERFACE FromBiUnitHexahedron2UnitHexahedron_
  MODULE PURE SUBROUTINE FromBiUnitHexahedron2UnitHexahedron1_(xin, ans, &
                                                               nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the unit hexahedron
    !! `SIZE(ans, 1) >= 3`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written in `ans`, `nrow = 3`
    !! number of columns written in `ans`, `ncol = SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitHexahedron2UnitHexahedron1_
END INTERFACE FromBiUnitHexahedron2UnitHexahedron_

!----------------------------------------------------------------------------
!                                          FromUnitHexahedron2BiUnitHexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the unit to the biunit hexahedron.
!
! Maps the points `xin` of the unit hexahedron [0,1]^3 to the biunit
! hexahedron [-1,1]^3. This is the inverse of
! [[FromBiUnitHexahedron2UnitHexahedron]].
!
! Changes:
!   - 2026-12-12: `ans` has 3 rows, also if `xin` has more
!
! Returns:
!   ans : REAL(DFP) - points in the biunit hexahedron,
!     `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$ ans_{ij} = 2 x_{ij} - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitHexahedron2BiUnitHexahedron_test_1.F90)
!
! See also: [[FromUnitHexahedron2BiUnitHexahedron_]]

INTERFACE FromUnitHexahedron2BiUnitHexahedron
  MODULE PURE FUNCTION FromUnitHexahedron2BiUnitHexahedron1(xin) &
    & RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! points in the biunit hexahedron, `SHAPE(ans) = [3, N]`
  END FUNCTION FromUnitHexahedron2BiUnitHexahedron1
END INTERFACE FromUnitHexahedron2BiUnitHexahedron

!----------------------------------------------------------------------------
!                                        FromUnitHexahedron2BiUnitHexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-09
! summary: Unit to biunit hexahedron without allocation.
!
! Maps points of the unit hexahedron [0,1]^3 to the biunit hexahedron
! [-1,1]^3. It gives the same result as
! [[FromUnitHexahedron2BiUnitHexahedron]].
! It writes the result into the preallocated array `ans`.
!
! The routine writes `ans(1:nrow, 1:ncol)`. It does not change other
! entries of `ans`.
!
! Formula:
!   $$ ans_{ij} = 2 x_{ij} - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitHexahedron2BiUnitHexahedron__test_1.F90)
!
! See also: [[FromUnitHexahedron2BiUnitHexahedron]]

INTERFACE FromUnitHexahedron2BiUnitHexahedron_

  MODULE PURE SUBROUTINE FromUnitHexahedron2BiUnitHexahedron1_(xin, ans, &
                                                               nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the biunit hexahedron
    !! `SIZE(ans, 1) >= 3`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written in `ans`, `nrow = 3`
    !! number of columns written in `ans`, `ncol = SIZE(xin, 2)`
  END SUBROUTINE FromUnitHexahedron2BiUnitHexahedron1_
END INTERFACE FromUnitHexahedron2BiUnitHexahedron_

!----------------------------------------------------------------------------
!                                                     FromBiUnitLine2UnitLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit line to the unit line.
!
! Maps each point of the biunit line [-1, 1] to the unit line [0, 1].
!
! Returns:
!   ans : REAL(DFP) - coordinates in [0, 1], `SIZE(ans) = SIZE(xin)`
!
! Formula:
!   $$ ans_i = \frac{1 + x_i}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitLine2UnitLine_test_1.F90)
!
! See also: [[FromUnitLine2BiUnitLine]], [[FromBiUnitLine2UnitLine_]]

INTERFACE
  MODULE PURE FUNCTION FromBiUnitLine2UnitLine(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in the biunit line, in [-1, 1]
    REAL(DFP) :: ans(SIZE(xin))
    !! coordinates in the unit line, `SIZE(ans) = SIZE(xin)`
  END FUNCTION FromBiUnitLine2UnitLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                   FromBiUnitLine2UnitLine_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Maps the biunit line to the unit line without allocation.
!
! Maps each point of the biunit line [-1, 1] to the unit line [0, 1].
! It does not allocate memory.
!
! The routine writes the result to `ans(1:tsize)`, with
! `tsize = SIZE(xin)`. It does not change the other entries of `ans`.
!
! Formula:
!   $$ ans_i = \frac{1 + x_i}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitLine2UnitLine__test_1.F90)
!
! See also: [[FromBiUnitLine2UnitLine]]

INTERFACE
  MODULE PURE SUBROUTINE FromBiUnitLine2UnitLine_(xin, ans, tsize)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in the biunit line, in [-1, 1]
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coordinates in the unit line, `SIZE(ans) >= SIZE(xin)`,
    !! the routine writes only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `SIZE(xin)`
  END SUBROUTINE FromBiUnitLine2UnitLine_
END INTERFACE

!----------------------------------------------------------------------------
!                                                    FromUnitLine2BiUnitLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the unit line to the biunit line.
!
! Maps each point of the unit line [0, 1] to the biunit line [-1, 1].
! It is the inverse of [[FromBiUnitLine2UnitLine]].
!
! Returns:
!   ans : REAL(DFP) - coordinates in [-1, 1], `SIZE(ans) = SIZE(xin)`
!
! Formula:
!   $$ ans_i = 2 x_i - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitLine2BiUnitLine_test_1.F90)
!
! See also: [[FromBiUnitLine2UnitLine]], [[FromUnitLine2BiUnitLine_]]

INTERFACE
  MODULE PURE FUNCTION FromUnitLine2BiUnitLine(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in the unit line, in [0, 1]
    REAL(DFP) :: ans(SIZE(xin))
    !! coordinates in the biunit line, `SIZE(ans) = SIZE(xin)`
  END FUNCTION FromUnitLine2BiUnitLine
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-03
! summary: Maps the unit line to the biunit line without allocation.
!
! Maps each point of the unit line [0, 1] to the biunit line [-1, 1].
! It does not allocate memory.
!
! The routine writes the result to `ans(1:tsize)`, with
! `tsize = SIZE(xin)`. It does not change the other entries of `ans`.
!
! Formula:
!   $$ ans_i = 2 x_i - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitLine2BiUnitLine__test_1.F90)
!
! See also: [[FromUnitLine2BiUnitLine]]

INTERFACE
  MODULE PURE SUBROUTINE FromUnitLine2BiUnitLine_(xin, ans, tsize)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in the unit line, in [0, 1]
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coordinates in the biunit line, `SIZE(ans) >= SIZE(xin)`,
    !! the routine writes only `ans(1:tsize)`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written, `SIZE(xin)`
  END SUBROUTINE FromUnitLine2BiUnitLine_
END INTERFACE

!----------------------------------------------------------------------------
!                                                             FromLine2Line_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-27
! summary: Maps points between the unit and the biunit line.
!
! Maps the points `xin` from the reference line `from` to the reference
! line `to`. It does not allocate memory.
!
! The routine writes the result to `ans(1:SIZE(xin))`.
! Only the first letter of `from` and `to` counts, in any case.
!
! - "B" is the biunit line [-1, 1].
! - "U" is the unit line [0, 1].
!
! If `from` and `to` name the same line, the routine copies `xin` to
! `ans`. For any other value, it does not change `ans`.
!
! Changes:
!   - 2026-12-12: new optional argument `tsize`
!
! Formula:
!   $$ \text{B to U: } ans_i = \frac{1 + x_i}{2}, \quad
!      \text{U to B: } ans_i = 2 x_i - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromLine2Line__test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromLine2Line__test_2.F90)
! - [test 3](|base|MappingUtility/examples/FromLine2Line__test_3.F90)
!   with `tsize`

INTERFACE
  MODULE PURE SUBROUTINE FromLine2Line_(xin, ans, from, to, tsize)
    REAL(DFP), INTENT(IN) :: xin(:)
    !! coordinates in the line `from`
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coordinates in the line `to`, `SIZE(ans) >= SIZE(xin)`,
    !! the routine writes only `ans(1:SIZE(xin))`
    CHARACTER(*), INTENT(IN) :: from
    !! reference line of `xin`, "BIUNIT" or "UNIT"
    CHARACTER(*), INTENT(IN) :: to
    !! reference line of `ans`, "BIUNIT" or "UNIT"
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: tsize
    !! number of entries written, `SIZE(xin)`, or 0 for other names
  END SUBROUTINE FromLine2Line_
END INTERFACE

!----------------------------------------------------------------------------
!                                             FromBiUnitTriangle2BiUnitSqr
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit triangle to the biunit square.
!
! Maps points of the biunit triangle to the biunit square [-1, 1]^2.
! The biunit triangle has vertices (-1,-1), (1,-1) and (-1,1).
! The map uses collapsed (Duffy) coordinates.
!
! - Vertex 1 goes to (-1,-1).
! - Vertex 2 goes to (1,-1).
! - Vertex 3 is the collapsed point. It goes to (-1,1).
!
! @note
! At vertex 3, `y = 1`, so the formula divides by zero. The routine sets
! the first coordinate to -1 there.
! @endnote
!
! The generic name is `FromBiUnitTriangle2BiUnitQuadrangle`.
! Away from vertex 3, this map is the inverse of
! [[FromBiUnitQuadrangle2BiUnitTriangle]].
!
! Returns:
!   ans : REAL(DFP) - points in the biunit square, `SHAPE(ans) = [2, N]`
!
! Formula:
!   $$ \xi = \frac{1 + 2x + y}{1 - y}, \quad \eta = y $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTriangle2BiUnitQuadrangle_test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromBiUnitTriangle2BiUnitQuadrangle_test_2.F90)
!
! See also: [[FromBiUnitQuadrangle2BiUnitTriangle]],
! [[FromUnitTriangle2BiUnitQuadrangle]]

INTERFACE FromBiUnitTriangle2BiUnitQuadrangle
  MODULE PURE FUNCTION FromBiUnitTriangle2BiUnitSqr(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit triangle, `SHAPE(xin) = [2, N]`
    !! column j holds the coordinates (x, y) of point j
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! points in the biunit square
  END FUNCTION FromBiUnitTriangle2BiUnitSqr
END INTERFACE FromBiUnitTriangle2BiUnitQuadrangle

!----------------------------------------------------------------------------
!                                             FromBiUnitSqr2BiUnitTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit square to the biunit triangle.
!
! Maps points of the biunit square [-1, 1]^2 to the biunit triangle.
! The biunit triangle has vertices (-1,-1), (1,-1) and (-1,1).
!
! - Square vertices 1 and 2 go to triangle vertices 1 and 2.
! - The top edge of the square, `eta = 1`, collapses to vertex 3.
!
! The generic name is `FromBiUnitQuadrangle2BiUnitTriangle`.
!
! Returns:
!   ans : REAL(DFP) - points in the biunit triangle, `SHAPE(ans) = [2, N]`
!
! Formula:
!   $$ x = \frac{(1 + \xi)(1 - \eta)}{2} - 1, \quad y = \eta $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitQuadrangle2BiUnitTriangle_test_1.F90)
!
! See also: [[FromBiUnitTriangle2BiUnitQuadrangle]],
! [[FromBiUnitQuadrangle2UnitTriangle]]

INTERFACE FromBiUnitQuadrangle2BiUnitTriangle
  MODULE PURE FUNCTION FromBiUnitSqr2BiUnitTriangle(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit square, `SHAPE(xin) = [2, N]`
    !! column j holds the coordinates (xi, eta) of point j
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! points in the biunit triangle
  END FUNCTION FromBiUnitSqr2BiUnitTriangle
END INTERFACE FromBiUnitQuadrangle2BiUnitTriangle

!----------------------------------------------------------------------------
!                                             FromUnitTriangle2BiUnitSqr
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the unit triangle to the biunit square.
!
! Maps points of the unit triangle to the biunit square [-1, 1]^2.
! The unit triangle has vertices (0,0), (1,0) and (0,1).
! The map uses collapsed (Duffy) coordinates.
!
! - Vertex 1 goes to (-1,-1).
! - Vertex 2 goes to (1,-1).
! - Vertex 3 is the collapsed point. It goes to (-1,1).
!
! @note
! At vertex 3, `y = 1`, so the formula divides by zero. The routine sets
! the first coordinate to -1 there.
! @endnote
!
! The generic name is `FromUnitTriangle2BiUnitQuadrangle`.
!
! Returns:
!   ans : REAL(DFP) - points in the biunit square, `SHAPE(ans) = [2, N]`
!
! Formula:
!   $$ \xi = \frac{2x + y - 1}{1 - y}, \quad \eta = 2y - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTriangle2BiUnitQuadrangle_test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromUnitTriangle2BiUnitQuadrangle_test_2.F90)
!
! See also: [[FromBiUnitQuadrangle2UnitTriangle]],
! [[FromBiUnitTriangle2BiUnitQuadrangle]]

INTERFACE FromUnitTriangle2BiUnitQuadrangle
  MODULE PURE FUNCTION FromUnitTriangle2BiUnitSqr(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit triangle, `SHAPE(xin) = [2, N]`
    !! column j holds the coordinates (x, y) of point j
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! points in the biunit square
  END FUNCTION FromUnitTriangle2BiUnitSqr
END INTERFACE FromUnitTriangle2BiUnitQuadrangle

!----------------------------------------------------------------------------
!                                             FromBiUnitSqr2UnitTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit square to the unit triangle.
!
! Maps points of the biunit square [-1, 1]^2 to the unit triangle.
! The unit triangle has vertices (0,0), (1,0) and (0,1).
!
! - Square vertices 1 and 2 go to triangle vertices 1 and 2.
! - The top edge of the square, `eta = 1`, collapses to vertex 3.
!
! The generic name is `FromBiUnitQuadrangle2UnitTriangle`.
!
! Returns:
!   ans : REAL(DFP) - points in the unit triangle, `SHAPE(ans) = [2, N]`
!
! Formula:
!   $$ x = \frac{(1 + \xi)(1 - \eta)}{4}, \quad y = \frac{1 + \eta}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitQuadrangle2UnitTriangle_test_1.F90)
!
! See also: [[FromUnitTriangle2BiUnitQuadrangle]],
! [[FromBiUnitQuadrangle2BiUnitTriangle]]

INTERFACE FromBiUnitQuadrangle2UnitTriangle
  MODULE PURE FUNCTION FromBiUnitSqr2UnitTriangle(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit square, `SHAPE(xin) = [2, N]`
    !! column j holds the coordinates (xi, eta) of point j
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! points in the unit triangle
  END FUNCTION FromBiUnitSqr2UnitTriangle
END INTERFACE FromBiUnitQuadrangle2UnitTriangle

!----------------------------------------------------------------------------
!                                                     FromTriangle2Triangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points between triangles without allocation.
!
! Maps the points `xin` from the reference triangle `from` to the
! triangle `to`. It does not allocate memory.
!
! Only the first letter of `from` and `to` counts, in any case.
! The routine supports these cases.
!
! - "BIUNIT" to "UNIT", and "UNIT" to "BIUNIT".
! - "BIUNIT" to "BIUNIT", and "UNIT" to "UNIT". It copies `xin`.
! - "UNIT" or "BIUNIT" to "TRIANGLE". The target triangle has vertices
!   `x1`, `x2` and `x3`, with any number of coordinates.
!
! In the first two cases, `nrow = 2`. In the last case,
! `nrow = SIZE(x1)`. In all cases, `ncol = SIZE(xin, 2)`. The routine
! writes the result to `ans(1:nrow, 1:ncol)`.
!
! For any other case, it writes nothing and sets `nrow = ncol = 0`.
! The same happens if `to` is "TRIANGLE" and one of `x1`, `x2` and
! `x3` is missing.
!
! @note
! Pass a copy of the points if `xin` is a part of `ans`. The routine
! reads each point before it writes the point. But the Fortran standard
! does not allow the two arguments to share memory.
! @endnote
!
! Changes:
!   - 2026-12-12: The first two cases write 2 rows, also if `xin` has more
!
! Formula:
!   $$ \text{B to U: } \frac{1 + \mathbf{x}}{2}, \quad
!      \text{U to B: } 2\mathbf{x} - 1, \quad
!      \text{U to T: } \mathbf{x}_1 + (\mathbf{x}_2 - \mathbf{x}_1)\xi
!      + (\mathbf{x}_3 - \mathbf{x}_1)\eta $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromTriangle2Triangle__test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromTriangle2Triangle__test_2.F90)
! - [test 3](|base|MappingUtility/examples/FromTriangle2Triangle__test_3.F90)
!   `xin` and `ans` share memory

INTERFACE
  MODULE PURE SUBROUTINE FromTriangle2Triangle_(xin, ans, nrow, ncol, &
                                                from, to, x1, x2, x3)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the triangle `from`, `SHAPE(xin) = [2, N]`
    !! column j holds the coordinates of point j
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the triangle `to`
    !! `SIZE(ans, 1) >= nrow`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    !! `ncol = SIZE(xin, 2)`
    CHARACTER(*), INTENT(IN) :: from
    !! reference triangle of `xin`, "BIUNIT" or "UNIT"
    CHARACTER(*), INTENT(IN) :: to
    !! target triangle, "BIUNIT", "UNIT" or "TRIANGLE"
    REAL(DFP), OPTIONAL, INTENT(IN) :: x1(:)
    !! vertex 1 of the physical triangle, `SIZE(x1) = nsd`
    !! needed when `to` is "TRIANGLE"
    REAL(DFP), OPTIONAL, INTENT(IN) :: x2(:)
    !! vertex 2 of the physical triangle, `SIZE(x2) = nsd`
    !! needed when `to` is "TRIANGLE"
    REAL(DFP), OPTIONAL, INTENT(IN) :: x3(:)
    !! vertex 3 of the physical triangle, `SIZE(x3) = nsd`
    !! needed when `to` is "TRIANGLE"
  END SUBROUTINE FromTriangle2Triangle_
END INTERFACE

!----------------------------------------------------------------------------
!                                                       FromTriangle2Square_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from a reference triangle to the biunit square.
!
! Maps the points `xin` of a reference triangle to the biunit square
! [-1, 1]^2. The map uses collapsed (Duffy) coordinates.
!
! Only the first letter of `from` and `to` counts, in any case.
! The routine supports these cases.
!
! - "BIUNIT" to "BIUNIT": the biunit triangle to the biunit square.
! - "UNIT" to "BIUNIT": the unit triangle to the biunit square.
!
! For any other case, the routine does not change `ans`.
! It writes only `ans(1:2, 1:SIZE(xin, 2))`, so `ans` may be larger.
!
! @note
! Vertex 3 of the triangle is the collapsed point. There the formula
! divides by zero, so the routine sets the first coordinate to -1. It
! does the same if `1 - y` is at most `100 * EPSILON(1.0_DFP)`.
! @endnote
!
! Changes:
!   - 2026-12-12: vertex 3 has a tolerance, so round-off does not matter
!   - 2026-12-12: new optional arguments `nrow` and `ncol`
!
! Formula:
!   $$ \text{B to B: } \xi = \frac{1 + 2x + y}{1 - y}, \ \eta = y; \quad
!      \text{U to B: } \xi = \frac{2x + y - 1}{1 - y}, \ \eta = 2y - 1 $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromTriangle2Square__test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromTriangle2Square__test_2.F90)
! - [test 3](|base|MappingUtility/examples/FromTriangle2Square__test_3.F90)
!   points that differ from vertex 3 by round-off
!
! See also: [[FromSquare2Triangle_]]

INTERFACE
  MODULE PURE SUBROUTINE FromTriangle2Square_(xin, ans, from, to, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the triangle `from`, `SHAPE(xin) = [2, N]`
    !! column j holds the coordinates (x, y) of point j
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the biunit square
    !! `SIZE(ans, 1) >= 2`, `SIZE(ans, 2) >= N`
    CHARACTER(*), INTENT(IN) :: from
    !! reference triangle of `xin`, "BIUNIT" or "UNIT"
    CHARACTER(*), INTENT(IN) :: to
    !! target square, "BIUNIT"
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, 2 and `SIZE(xin, 2)`,
    !! both are 0 for other names
  END SUBROUTINE FromTriangle2Square_
END INTERFACE

!----------------------------------------------------------------------------
!                                                       FromSquare2Triangle_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-19
! summary: Maps points from the biunit square to a reference triangle.
!
! Maps the points `xin` of the biunit square [-1, 1]^2 to a reference
! triangle. The top edge of the square collapses to vertex 3.
!
! Only the first letter of `from` and `to` counts, in any case.
! The routine supports these cases.
!
! - "BIUNIT" to "BIUNIT": the square to the biunit triangle.
! - "BIUNIT" to "UNIT": the square to the unit triangle.
!
! It writes `ans(1:nrow, 1:ncol)`, with `nrow = 2` and
! `ncol = SIZE(xin, 2)`.
!
! For any other case, the routine does not change `ans`. It sets
! `nrow = ncol = 0`.
!
! Changes:
!   - 2026-12-12: Sets `nrow = ncol = 0` for names it does not support
!
! Formula:
!   $$ \text{B to B: } x = \frac{(1 + \xi)(1 - \eta)}{2} - 1, \ y = \eta;
!      \quad \text{B to U: } x = \frac{(1 + \xi)(1 - \eta)}{4}, \
!      y = \frac{1 + \eta}{2} $$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromSquare2Triangle__test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromSquare2Triangle__test_2.F90)
!   names it does not support
!
! See also: [[FromTriangle2Square_]]

INTERFACE
  MODULE PURE SUBROUTINE FromSquare2Triangle_(xin, ans, from, to, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit square, `SHAPE(xin) = [2, N]`
    !! column j holds the coordinates (xi, eta) of point j
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the triangle `to`
    !! `SIZE(ans, 1) >= 2`, `SIZE(ans, 2) >= N`
    CHARACTER(*), INTENT(IN) :: from
    !! reference square of `xin`, "BIUNIT"
    CHARACTER(*), INTENT(IN) :: to
    !! target triangle, "BIUNIT" or "UNIT"
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    !! `nrow = 2`, `ncol = SIZE(xin, 2)`, or both 0 for other names
  END SUBROUTINE FromSquare2Triangle_
END INTERFACE

!----------------------------------------------------------------------------
!                                              BarycentricCoordUnitTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Barycentric coordinates of points in the unit triangle.
!
! Returns the barycentric coordinates of the points `xin` in the unit
! triangle with vertices (0,0), (1,0) and (0,1).
!
! The three coordinates of a point sum to one.
! At vertex `k` they form the `k`-th unit vector.
!
! Returns:
!   ans : REAL(DFP), rank 2 - barycentric coordinates
!
! Formula:
!   $$\lambda_1 = 1 - x - y, \quad \lambda_2 = x, \quad \lambda_3 = y$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordUnitTriangle_test_1.F90)
!
! See also: [[BarycentricCoordBiUnitTriangle]],
! [[BarycentricCoordTriangle]]

INTERFACE
  MODULE PURE FUNCTION BarycentricCoordUnitTriangle(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [2, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! `ans(k, j)` is the coordinate of point `j` for vertex `k`
  END FUNCTION BarycentricCoordUnitTriangle
END INTERFACE

!----------------------------------------------------------------------------
!                                            BarycentricCoordBiUnitTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Barycentric coordinates of points in the biunit triangle.
!
! Returns the barycentric coordinates of the points `xin` in the biunit
! triangle with vertices (-1,-1), (1,-1) and (-1,1).
!
! The three coordinates of a point sum to one.
!
! Returns:
!   ans : REAL(DFP), rank 2 - barycentric coordinates
!
! Formula:
!   $$\lambda_1 = -\frac{x + y}{2}, \quad \lambda_2 = \frac{1 + x}{2},
!     \quad \lambda_3 = \frac{1 + y}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordBiUnitTriangle_test_1.F90)
!
! See also: [[BarycentricCoordUnitTriangle]],
! [[BarycentricCoordTriangle]]

INTERFACE
  MODULE PURE FUNCTION BarycentricCoordBiUnitTriangle(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [2, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! `ans(k, j)` is the coordinate of point `j` for vertex `k`
  END FUNCTION BarycentricCoordBiUnitTriangle
END INTERFACE

!----------------------------------------------------------------------------
!                                                   BarycentricCoordTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-03
! summary: Barycentric coordinates in a reference triangle.
!
! Returns the barycentric coordinates of the points `xin` in the
! reference triangle chosen by `refTriangle`.
!
! Only the first letter of `refTriangle` counts, in any case.
!
! - `"UNIT"` gives the unit triangle, as in
!   [[BarycentricCoordUnitTriangle]].
! - `"BIUNIT"` gives the biunit triangle, as in
!   [[BarycentricCoordBiUnitTriangle]].
!
! @warning
! For any other `refTriangle`, all values of `ans` are zero.
! @endwarning
!
! Changes:
!   - 2026-12-12: Returns zeros for names it does not support
!
! Returns:
!   ans : REAL(DFP), rank 2 - barycentric coordinates
!
! Formula:
!   $$\sum_{k=1}^{3} \lambda_k = 1, \quad
!     \mathbf{x} = \sum_{k=1}^{3} \lambda_k \mathbf{v}_k$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordTriangle_test_1.F90)
! - [test 2](|base|MappingUtility/examples/BarycentricCoordTriangle_test_2.F90)
!   a name it does not support
!
! See also: [[BarycentricCoordTriangle_]]

INTERFACE
  MODULE PURE FUNCTION BarycentricCoordTriangle(xin, refTriangle) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [2, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! `ans(k, j)` is the coordinate of point `j` for vertex `k`
    CHARACTER(*), INTENT(IN) :: refTriangle
    !! reference triangle, `"UNIT"` or `"BIUNIT"`
  END FUNCTION BarycentricCoordTriangle
END INTERFACE

!----------------------------------------------------------------------------
!                                                   BarycentricCoordTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-04-22
! summary: Barycentric coordinates in a triangle, no allocation.
!
! Computes the barycentric coordinates of the points `xin` in the
! reference triangle chosen by `refTriangle`.
! It writes them to `ans(1:3, 1:SIZE(xin, 2))`.
! The array `ans` may be larger. Other entries are not changed.
!
! Only the first letter of `refTriangle` counts, in any case.
! The values are `"UNIT"` and `"BIUNIT"`.
! For any other value, `ans` is not changed.
!
! Changes:
!   - 2026-12-12: new optional arguments `nrow` and `ncol`
!
! Formula:
!   $$\sum_{k=1}^{3} \lambda_k = 1, \quad
!     \mathbf{x} = \sum_{k=1}^{3} \lambda_k \mathbf{v}_k$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordTriangle__test_1.F90)
! - [test 2](|base|MappingUtility/examples/BarycentricCoordTriangle__test_2.F90)
! - [test 3](|base|MappingUtility/examples/BarycentricCoordTriangle__test_3.F90)
!   with `nrow` and `ncol`
!
! See also: [[BarycentricCoordTriangle]]

INTERFACE
  MODULE PURE SUBROUTINE BarycentricCoordTriangle_(xin, refTriangle, ans, &
                                                   nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [2, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! barycentric coordinates in `ans(1:3, 1:N)`,
    !! `SIZE(ans, 1) >= 3` and `SIZE(ans, 2) >= N`
    CHARACTER(*), INTENT(IN) :: refTriangle
    !! reference triangle, `"UNIT"` or `"BIUNIT"`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, 3 and `SIZE(xin, 2)`,
    !! both are 0 for other names
  END SUBROUTINE BarycentricCoordTriangle_
END INTERFACE

!----------------------------------------------------------------------------
!                                            FromBiUnitTriangle2UnitTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Maps points from the biunit to the unit triangle.
!
! Maps the points `xin` of the biunit triangle to the unit triangle.
!
! - The biunit triangle has vertices (-1,-1), (1,-1) and (-1,1).
! - The unit triangle has vertices (0,0), (1,0) and (0,1).
!
! Returns:
!   ans : REAL(DFP), rank 2 - points in the unit triangle
!
! Formula:
!   $$\mathrm{ans}_{ij} = \frac{1 + x_{ij}}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTriangle2UnitTriangle_test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromBiUnitTriangle2UnitTriangle_test_2.F90)
!   `xin` has an extra row
!
! See also: [[FromUnitTriangle2BiUnitTriangle]]

INTERFACE
  MODULE PURE FUNCTION FromBiUnitTriangle2UnitTriangle(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit triangle, `SHAPE(xin) = [2, N]`
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! points in the unit triangle, `SHAPE(ans) = [2, N]`
  END FUNCTION FromBiUnitTriangle2UnitTriangle
END INTERFACE

!----------------------------------------------------------------------------
!                                            FromUnitTriangle2BiUnitTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Maps points from the unit to the biunit triangle.
!
! Maps the points `xin` of the unit triangle to the biunit triangle.
!
! - The unit triangle has vertices (0,0), (1,0) and (0,1).
! - The biunit triangle has vertices (-1,-1), (1,-1) and (-1,1).
!
! Returns:
!   ans : REAL(DFP), rank 2 - points in the biunit triangle
!
! Formula:
!   $$\mathrm{ans}_{ij} = 2 x_{ij} - 1$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTriangle2BiUnitTriangle_test_1.F90)
!
! See also: [[FromBiUnitTriangle2UnitTriangle]]

INTERFACE
  MODULE PURE FUNCTION FromUnitTriangle2BiUnitTriangle(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit triangle, `SHAPE(xin) = [2, N]`
    REAL(DFP) :: ans(2, SIZE(xin, 2))
    !! points in the biunit triangle, `SHAPE(ans) = [2, N]`
  END FUNCTION FromUnitTriangle2BiUnitTriangle
END INTERFACE

!----------------------------------------------------------------------------
!                                       FromBiUnitTetrahedron2UnitTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Maps points from the biunit to the unit tetrahedron.
!
! Maps the points `xin` of the biunit tetrahedron to the unit
! tetrahedron.
!
! - The biunit tetrahedron has vertices (-1,-1,-1), (1,-1,-1),
!   (-1,1,-1) and (-1,-1,1).
! - The unit tetrahedron has vertices (0,0,0), (1,0,0), (0,1,0) and
!   (0,0,1).
!
! Returns:
!   ans : REAL(DFP), rank 2 - points in the unit tetrahedron
!
! Formula:
!   $$\mathrm{ans}_{ij} = \frac{1 + x_{ij}}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTetrahedron2UnitTetrahedron_test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromBiUnitTetrahedron2UnitTetrahedron_test_2.F90)
!   `xin` has an extra row
!
! See also: [[FromBiUnitTetrahedron2UnitTetrahedron_]],
! [[FromUnitTetrahedron2BiUnitTetrahedron]]

INTERFACE
  MODULE PURE FUNCTION FromBiUnitTetrahedron2UnitTetrahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! points in the unit tetrahedron, `SHAPE(ans) = [3, N]`
  END FUNCTION FromBiUnitTetrahedron2UnitTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-09
! summary: Biunit to unit tetrahedron without allocation.
!
! Maps the points `xin` of the biunit tetrahedron to the unit
! tetrahedron.
! It writes the result to `ans(1:nrow, 1:ncol)`.
! The array `ans` may be larger. Other entries are not changed.
!
! Formula:
!   $$\mathrm{ans}_{ij} = \frac{1 + x_{ij}}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTetrahedron2UnitTetrahedron__test_1.F90)
!
! See also: [[FromBiUnitTetrahedron2UnitTetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FromBiUnitTetrahedron2UnitTetrahedron_(xin, &
                                                              ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the unit tetrahedron, written to `ans(1:nrow, 1:ncol)`,
    !! `SIZE(ans, 1) >= 3` and `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, 3 and `SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitTetrahedron2UnitTetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                      FromUnitTetrahedron2BiUnitTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Maps points from the unit to the biunit tetrahedron.
!
! Maps the points `xin` of the unit tetrahedron to the biunit
! tetrahedron.
!
! - The unit tetrahedron has vertices (0,0,0), (1,0,0), (0,1,0) and
!   (0,0,1).
! - The biunit tetrahedron has vertices (-1,-1,-1), (1,-1,-1),
!   (-1,1,-1) and (-1,-1,1).
!
! Returns:
!   ans : REAL(DFP), rank 2 - points in the biunit tetrahedron
!
! Formula:
!   $$\mathrm{ans}_{ij} = 2 x_{ij} - 1$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTetrahedron2BiUnitTetrahedron_test_1.F90)
!
! See also: [[FromUnitTetrahedron2BiUnitTetrahedron_]],
! [[FromBiUnitTetrahedron2UnitTetrahedron]]

INTERFACE
  MODULE PURE FUNCTION FromUnitTetrahedron2BiUnitTetrahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! points in the biunit tetrahedron, `SHAPE(ans) = [3, N]`
  END FUNCTION FromUnitTetrahedron2BiUnitTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-09
! summary: Unit to biunit tetrahedron without allocation.
!
! Maps the points `xin` of the unit tetrahedron to the biunit
! tetrahedron.
! It writes the result to `ans(1:nrow, 1:ncol)`.
! The array `ans` may be larger. Other entries are not changed.
!
! Formula:
!   $$\mathrm{ans}_{ij} = 2 x_{ij} - 1$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTetrahedron2BiUnitTetrahedron__test_1.F90)
!
! See also: [[FromUnitTetrahedron2BiUnitTetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FromUnitTetrahedron2BiUnitTetrahedron_(xin, &
                                                              ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the biunit tetrahedron, written to `ans(1:nrow, 1:ncol)`,
    !! `SIZE(ans, 1) >= 3` and `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, 3 and `SIZE(xin, 2)`
  END SUBROUTINE FromUnitTetrahedron2BiUnitTetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                          FromBiUnitTetrahedron2Tetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Maps points from the biunit tetrahedron to a tetrahedron.
!
! Maps points of the biunit tetrahedron to a tetrahedron in 3D.
! The target tetrahedron has the vertices `x1`, `x2`, `x3` and `x4`.
!
! The map is affine. Vertex `k` of the biunit tetrahedron goes to `xk`.
! The weights are the barycentric coordinates of the biunit tetrahedron.
!
! Returns:
!   ans : REAL(DFP) - mapped points, `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$\mathbf{x} = -\frac{1 + \xi + \eta + \zeta}{2}\mathbf{x}_1
!     + \frac{1 + \xi}{2}\mathbf{x}_2 + \frac{1 + \eta}{2}\mathbf{x}_3
!     + \frac{1 + \zeta}{2}\mathbf{x}_4$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTetrahedron2Tetrahedron_test_1.F90)
!
! See also: [[FromUnitTetrahedron2Tetrahedron]],
! [[FromBiUnitTetrahedron2Tetrahedron_]]

INTERFACE
  MODULE PURE FUNCTION FromBiUnitTetrahedron2Tetrahedron(xin, x1, x2, x3, &
                                                         x4) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(IN) :: x1(3)
    !! Coordinate of tetrahedron node 1
    REAL(DFP), INTENT(IN) :: x2(3)
    !! Coordinate of tetrahedron node 2
    REAL(DFP), INTENT(IN) :: x3(3)
    !! Coordinate of tetrahedron node 3
    REAL(DFP), INTENT(IN) :: x4(3)
    !! Coordinate of tetrahedron node 4
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! mapped points
  END FUNCTION FromBiUnitTetrahedron2Tetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                         FromBiUnitTetrahedron2Tetrahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Biunit tetrahedron to a tetrahedron without allocation.
!
! Maps points of the biunit tetrahedron to a tetrahedron in 3D.
! It does the same as [[FromBiUnitTetrahedron2Tetrahedron]], but it
! writes into an existing array and does not allocate.
!
! The routine writes `ans(1:nrow, 1:ncol)` and sets `nrow = 3` and
! `ncol = SIZE(xin, 2)`. It leaves the rest of `ans` unchanged.
!
! Formula:
!   $$\mathbf{x} = -\frac{1 + \xi + \eta + \zeta}{2}\mathbf{x}_1
!     + \frac{1 + \xi}{2}\mathbf{x}_2 + \frac{1 + \eta}{2}\mathbf{x}_3
!     + \frac{1 + \zeta}{2}\mathbf{x}_4$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTetrahedron2Tetrahedron__test_1.F90)
!
! See also: [[FromBiUnitTetrahedron2Tetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FromBiUnitTetrahedron2Tetrahedron_(xin, x1, x2, &
                                                    x3, x4, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(IN) :: x1(3)
    !! Coordinate of tetrahedron node 1
    REAL(DFP), INTENT(IN) :: x2(3)
    !! Coordinate of tetrahedron node 2
    REAL(DFP), INTENT(IN) :: x3(3)
    !! Coordinate of tetrahedron node 3
    REAL(DFP), INTENT(IN) :: x4(3)
    !! Coordinate of tetrahedron node 4
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! mapped points, `SIZE(ans, 1) >= 3`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written, always 3
    !! number of columns written, `SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitTetrahedron2Tetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                            FromUnitTetrahedron2Tetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-27
! summary: Maps points from the unit tetrahedron to a tetrahedron.
!
! Maps points of the unit tetrahedron to a tetrahedron in 3D.
! The target tetrahedron has the vertices `x1`, `x2`, `x3` and `x4`.
!
! The map is affine. Vertex `k` of the unit tetrahedron goes to `xk`.
!
! Returns:
!   ans : REAL(DFP) - mapped points, `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$\mathbf{x} = (1 - \xi - \eta - \zeta)\mathbf{x}_1
!     + \xi\mathbf{x}_2 + \eta\mathbf{x}_3 + \zeta\mathbf{x}_4$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTetrahedron2Tetrahedron_test_1.F90)
!
! See also: [[FromUnitTetrahedron2Tetrahedron_]],
! [[FromBiUnitTetrahedron2Tetrahedron]]

INTERFACE
  MODULE PURE FUNCTION FromUnitTetrahedron2Tetrahedron(xin, x1, x2, x3, x4) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(IN) :: x1(3)
    !! Coordinate of tetrahedron node 1
    REAL(DFP), INTENT(IN) :: x2(3)
    !! Coordinate of tetrahedron node 2
    REAL(DFP), INTENT(IN) :: x3(3)
    !! Coordinate of tetrahedron node 3
    REAL(DFP), INTENT(IN) :: x4(3)
    !! Coordinate of tetrahedron node 4
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! mapped points
  END FUNCTION FromUnitTetrahedron2Tetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                           FromUnitTetrahedron2Tetrahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-28
! summary: Unit tetrahedron to a tetrahedron without allocation.
!
! Maps points of the unit tetrahedron to a tetrahedron in 3D.
! It does the same as [[FromUnitTetrahedron2Tetrahedron]], but it
! writes into an existing array and does not allocate.
!
! The routine writes `ans(1:nrow, 1:ncol)` and sets `nrow = 3` and
! `ncol = SIZE(xin, 2)`. It leaves the rest of `ans` unchanged.
!
! Formula:
!   $$\mathbf{x} = (1 - \xi - \eta - \zeta)\mathbf{x}_1
!     + \xi\mathbf{x}_2 + \eta\mathbf{x}_3 + \zeta\mathbf{x}_4$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTetrahedron2Tetrahedron__test_1.F90)
!
! See also: [[FromUnitTetrahedron2Tetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FromUnitTetrahedron2Tetrahedron_(xin, x1, x2, x3, &
                                                        x4, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(IN) :: x1(3)
    !! Coordinate of tetrahedron node 1
    REAL(DFP), INTENT(IN) :: x2(3)
    !! Coordinate of tetrahedron node 2
    REAL(DFP), INTENT(IN) :: x3(3)
    !! Coordinate of tetrahedron node 3
    REAL(DFP), INTENT(IN) :: x4(3)
    !! Coordinate of tetrahedron node 4
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! mapped points, `SIZE(ans, 1) >= 3`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written, always 3
    !! number of columns written, `SIZE(xin, 2)`
  END SUBROUTINE FromUnitTetrahedron2Tetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                            BarycentricCoordUnitTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Barycentric coordinates of points in the unit tetrahedron.
!
! Returns the barycentric coordinates of points in the unit
! tetrahedron. Its vertices are (0,0,0), (1,0,0), (0,1,0) and (0,0,1).
!
! `ans(k, j)` is the coordinate of point `j` for vertex `k`. The four
! coordinates of a point sum to one.
!
! Returns:
!   ans : REAL(DFP) - barycentric coordinates, `SHAPE(ans) = [4, N]`
!
! Formula:
!   $$\lambda_1 = 1 - x - y - z, \quad \lambda_2 = x, \quad
!     \lambda_3 = y, \quad \lambda_4 = z$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordUnitTetrahedron_test_1.F90)
!
! See also: [[BarycentricCoordUnitTetrahedron_]],
! [[BarycentricCoordTetrahedron]]

INTERFACE
  MODULE PURE FUNCTION BarycentricCoordUnitTetrahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(4, SIZE(xin, 2))
    !! barycentric coordinates
  END FUNCTION BarycentricCoordUnitTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-30
! summary: Barycentric coordinates in the unit tetrahedron, no alloc.
!
! Returns the barycentric coordinates of points in the unit
! tetrahedron. It does the same as [[BarycentricCoordUnitTetrahedron]],
! but it writes into an existing array and does not allocate.
!
! The routine writes `ans(1:nrow, 1:ncol)` and sets `nrow = 4` and
! `ncol = SIZE(xin, 2)`. It leaves the rest of `ans` unchanged.
!
! Formula:
!   $$\lambda_1 = 1 - x - y - z, \quad \lambda_2 = x, \quad
!     \lambda_3 = y, \quad \lambda_4 = z$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordUnitTetrahedron__test_1.F90)
!
! See also: [[BarycentricCoordUnitTetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE BarycentricCoordUnitTetrahedron_(xin, ans, &
                                                          nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! barycentric coordinates, `SIZE(ans, 1) >= 4`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written, always 4
    !! number of columns written, `SIZE(xin, 2)`
  END SUBROUTINE BarycentricCoordUnitTetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                            BarycentricCoordBiUnitTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Barycentric coordinates of points in the biunit tetrahedron.
!
! Returns the barycentric coordinates of points in the biunit
! tetrahedron. Its vertices are (-1,-1,-1), (1,-1,-1), (-1,1,-1) and
! (-1,-1,1).
!
! `ans(k, j)` is the coordinate of point `j` for vertex `k`. The four
! coordinates of a point sum to one.
!
! Returns:
!   ans : REAL(DFP) - barycentric coordinates, `SHAPE(ans) = [4, N]`
!
! Formula:
!   $$\lambda_1 = -\frac{1 + x + y + z}{2}, \quad
!     \lambda_2 = \frac{1 + x}{2}, \quad \lambda_3 = \frac{1 + y}{2},
!     \quad \lambda_4 = \frac{1 + z}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordBiUnitTetrahedron_test_1.F90)
!
! See also: [[BarycentricCoordBiUnitTetrahedron_]],
! [[BarycentricCoordTetrahedron]]

INTERFACE
  MODULE PURE FUNCTION BarycentricCoordBiUnitTetrahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(4, SIZE(xin, 2))
    !! barycentric coordinates
  END FUNCTION BarycentricCoordBiUnitTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-30
! summary: Barycentric coordinates in biunit tetrahedron, no alloc.
!
! Returns the barycentric coordinates of points in the biunit
! tetrahedron. It does the same as
! [[BarycentricCoordBiUnitTetrahedron]], but it writes into an
! existing array and does not allocate.
!
! The routine writes `ans(1:nrow, 1:ncol)` and sets `nrow = 4` and
! `ncol = SIZE(xin, 2)`. It leaves the rest of `ans` unchanged.
!
! Formula:
!   $$\lambda_1 = -\frac{1 + x + y + z}{2}, \quad
!     \lambda_2 = \frac{1 + x}{2}, \quad \lambda_3 = \frac{1 + y}{2},
!     \quad \lambda_4 = \frac{1 + z}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordBiUnitTetrahedron__test_1.F90)
!
! See also: [[BarycentricCoordBiUnitTetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE BarycentricCoordBiUnitTetrahedron_(xin, &
                                                            ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! barycentric coordinates, `SIZE(ans, 1) >= 4`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows written, always 4
    !! number of columns written, `SIZE(xin, 2)`
  END SUBROUTINE BarycentricCoordBiUnitTetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                                BarycentricCoordTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-28
! summary: Barycentric coordinates in a reference tetrahedron.
!
! Returns the barycentric coordinates of points in a reference
! tetrahedron. The argument `refTetrahedron` selects the tetrahedron.
!
! Only the first letter of `refTetrahedron` counts, in upper or lower
! case.
!
! - `"UNIT"` gives the result of [[BarycentricCoordUnitTetrahedron]].
! - `"BIUNIT"` gives the result of [[BarycentricCoordBiUnitTetrahedron]].
!
! @warning
! For any other `refTetrahedron`, all values of `ans` are zero.
! @endwarning
!
! Changes:
!   - 2026-12-12: Returns zeros for names it does not support
!
! Returns:
!   ans : REAL(DFP) - barycentric coordinates, `SHAPE(ans) = [4, N]`
!
! Formula:
!   $$\sum_{k=1}^{4} \lambda_k = 1, \quad
!     \mathbf{x} = \sum_{k=1}^{4} \lambda_k \mathbf{v}_k$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordTetrahedron_test_1.F90)
! - [test 2](|base|MappingUtility/examples/BarycentricCoordTetrahedron_test_2.F90)
!   a name it does not support
!
! See also: [[BarycentricCoordTetrahedron_]]

INTERFACE
  MODULE PURE FUNCTION BarycentricCoordTetrahedron(xin, refTetrahedron) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(4, SIZE(xin, 2))
    !! barycentric coordinates
    CHARACTER(*), INTENT(IN) :: refTetrahedron
    !! reference tetrahedron, `"UNIT"` or `"BIUNIT"`
  END FUNCTION BarycentricCoordTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-06-30
! summary: Barycentric coordinates in a tetrahedron, no allocation.
!
! Returns the barycentric coordinates of points in a reference
! tetrahedron. It does the same as [[BarycentricCoordTetrahedron]],
! but it writes into an existing array and does not allocate.
!
! The routine writes `ans(1:nrow, 1:ncol)` and sets `nrow = 4` and
! `ncol = SIZE(xin, 2)`. It leaves the rest of `ans` unchanged.
!
! @warning
! For any other `refTetrahedron`, the routine does not change `ans`. It
! sets `nrow = ncol = 0`.
! @endwarning
!
! Changes:
!   - 2026-12-12: Sets `nrow = ncol = 0` for names it does not support
!
! Formula:
!   $$\sum_{k=1}^{4} \lambda_k = 1, \quad
!     \mathbf{x} = \sum_{k=1}^{4} \lambda_k \mathbf{v}_k$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/BarycentricCoordTetrahedron__test_1.F90)
! - [test 2](|base|MappingUtility/examples/BarycentricCoordTetrahedron__test_2.F90)
!   a name it does not support
!
! See also: [[BarycentricCoordTetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE BarycentricCoordTetrahedron_(xin, refTetrahedron, &
                                                      ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points, `SHAPE(xin) = [3, N]`
    CHARACTER(*), INTENT(IN) :: refTetrahedron
    !! reference tetrahedron, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! barycentric coordinates, `SIZE(ans, 1) >= 4`, `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, 4 and `SIZE(xin, 2)`
    !! both are 0 for other names of `refTetrahedron`
  END SUBROUTINE BarycentricCoordTetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                     FromBiUnitTetrahedron2BiUnitHexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-27
! summary: Maps points from the biunit tetrahedron to the biunit cube.
!
! Maps points of the biunit tetrahedron to the biunit hexahedron
! $[-1,1]^3$. It uses collapsed coordinates.
!
! The map is the inverse of [[FromBiUnitHexahedron2BiUnitTetrahedron]]
! inside the cube. The routine treats a value as zero when its absolute
! value is at most `100 * EPSILON(1.0_DFP)`.
!
! - The third coordinate does not change.
! - If `y + z = 0`, the first coordinate becomes -1. This is the edge
!   from vertex 3 to vertex 4.
! - If `z = 1`, the second coordinate becomes -1. This is vertex 4.
!
! Changes:
!   - 2026-12-12: the tolerance depends on `DFP`, it was `1.0E-12`
!
! Returns:
!   ans : REAL(DFP) - points in the biunit hexahedron,
!     `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$\xi = -\frac{2(1 + x)}{y + z} - 1, \quad
!     \eta = \frac{2(1 + y)}{1 - z} - 1, \quad \zeta = z$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTetrahedron2BiUnitHexahedron_test_1.F90)
!
! See also: [[FromBiUnitHexahedron2BiUnitTetrahedron]],
! [[FromBiUnitTetrahedron2BiUnitHexahedron_]]

INTERFACE
  MODULE PURE FUNCTION FromBiUnitTetrahedron2BiUnitHexahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! mapped points in the biunit hexahedron
  END FUNCTION FromBiUnitTetrahedron2BiUnitHexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                    FromBiUnitTetrahedron2BiUnitHexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Biunit tetrahedron to biunit cube without allocation.
!
! Maps points of the biunit tetrahedron to the biunit hexahedron.
! It writes the result to `ans` and never allocates. At the collapsed
! points it follows the rules of
! [[FromBiUnitTetrahedron2BiUnitHexahedron]].
!
! The routine writes only `ans(1:3, 1:SIZE(xin, 2))`.
! It sets `nrow` to 3 and `ncol` to `SIZE(xin, 2)`.
!
! Formula:
!   $$\xi = -\frac{2(1 + x)}{y + z} - 1, \quad
!     \eta = \frac{2(1 + y)}{1 - z} - 1, \quad \zeta = z$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitTetrahedron2BiUnitHexahedron__test_1.F90)
!
! See also: [[FromBiUnitTetrahedron2BiUnitHexahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FromBiUnitTetrahedron2BiUnitHexahedron_(xin, ans, &
                                                                 nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the biunit hexahedron
    !! `SIZE(ans, 1) >= 3` and `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, 3 and `SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitTetrahedron2BiUnitHexahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                      FromBiUnitHexahedron2BiUnitTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-27
! summary: Maps points from the biunit cube to the biunit tetrahedron.
!
! Maps points of the biunit hexahedron $[-1,1]^3$ to the biunit
! tetrahedron.
! It uses collapsed coordinates.
!
! - Cube vertices 1 and 2 go to tetrahedron vertices 1 and 2.
! - Cube vertices 3 and 4 both go to tetrahedron vertex 3.
! - The top face of the cube, vertices 5 to 8, goes to vertex 4.
!
! Returns:
!   ans : REAL(DFP) - points in the biunit tetrahedron,
!     `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$x = \frac{(1 + \xi)(1 - \eta)(1 - \zeta)}{4} - 1, \quad
!     y = \frac{(1 + \eta)(1 - \zeta)}{2} - 1, \quad z = \zeta$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2BiUnitTetrahedron_test_1.F90)
!
! See also: [[FromBiUnitHexahedron2BiUnitTetrahedron_]]

INTERFACE
  MODULE PURE FUNCTION FromBiUnitHexahedron2BiUnitTetrahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! mapped points in the biunit tetrahedron
  END FUNCTION FromBiUnitHexahedron2BiUnitTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-09
! summary: Biunit cube to biunit tetrahedron without allocation.
!
! Maps points of the biunit hexahedron to the biunit tetrahedron.
! It writes the result to `ans` and never allocates.
!
! The routine writes only `ans(1:3, 1:SIZE(xin, 2))`.
! It sets `nrow` to 3 and `ncol` to `SIZE(xin, 2)`.
!
! @note
! `ans` must have at least 3 rows and `SIZE(xin, 2)` columns.
! The routine does not check this.
! @endnote
!
! Formula:
!   $$x = \frac{(1 + \xi)(1 - \eta)(1 - \zeta)}{4} - 1, \quad
!     y = \frac{(1 + \eta)(1 - \zeta)}{2} - 1, \quad z = \zeta$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2BiUnitTetrahedron__test_1.F90)
!
! See also: [[FromBiUnitHexahedron2BiUnitTetrahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FromBiUnitHexahedron2BiUnitTetrahedron_(xin, ans, &
                                                                 nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the biunit tetrahedron, written to `ans(1:3, 1:N)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, `nrow = 3` and
    !! `ncol = SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitHexahedron2BiUnitTetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                      FromUnitTetrahedron2BiUnitHexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-27
! summary: Maps points from the unit tetrahedron to the biunit cube.
!
! Maps points of the unit tetrahedron to the biunit hexahedron
! $[-1,1]^3$.
! It uses collapsed coordinates.
!
! At the collapsed points it follows the rules of
! [[FromBiUnitTetrahedron2BiUnitHexahedron]].
!
! Returns:
!   ans : REAL(DFP) - points in the biunit hexahedron,
!     `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$\mathbf{x}_b = 2\mathbf{x} - 1, \quad
!     \xi = -\frac{2(1 + x_b)}{y_b + z_b} - 1, \quad
!     \eta = \frac{2(1 + y_b)}{1 - z_b} - 1, \quad \zeta = z_b$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTetrahedron2BiUnitHexahedron_test_1.F90)
!
! See also: [[FromBiUnitHexahedron2UnitTetrahedron]],
! [[FromUnitTetrahedron2BiUnitHexahedron_]]

INTERFACE
  MODULE PURE FUNCTION FromUnitTetrahedron2BiUnitHexahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! mapped points in the biunit hexahedron
  END FUNCTION FromUnitTetrahedron2BiUnitHexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                      FromUnitTetrahedron2BiUnitHexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Unit tetrahedron to biunit cube without allocation.
!
! Maps points of the unit tetrahedron to the biunit hexahedron.
! It writes the result to `ans` and never allocates. At the collapsed
! points it follows the rules of
! [[FromBiUnitTetrahedron2BiUnitHexahedron]].
!
! The routine writes only `ans(1:3, 1:SIZE(xin, 2))`.
! It sets `nrow` to 3 and `ncol` to `SIZE(xin, 2)`.
!
! Formula:
!   $$\mathbf{x}_b = 2\mathbf{x} - 1, \quad
!     \xi = -\frac{2(1 + x_b)}{y_b + z_b} - 1, \quad
!     \eta = \frac{2(1 + y_b)}{1 - z_b} - 1, \quad \zeta = z_b$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromUnitTetrahedron2BiUnitHexahedron__test_1.F90)
!
! See also: [[FromUnitTetrahedron2BiUnitHexahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FromUnitTetrahedron2BiUnitHexahedron_(xin, ans, &
                                                               nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the unit tetrahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the biunit hexahedron
    !! `SIZE(ans, 1) >= 3` and `SIZE(ans, 2) >= N`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, 3 and `SIZE(xin, 2)`
  END SUBROUTINE FromUnitTetrahedron2BiUnitHexahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                        FromBiUnitHexahedron2UnitTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-27
! summary: Maps points from the biunit cube to the unit tetrahedron.
!
! Maps points of the biunit hexahedron $[-1,1]^3$ to the unit
! tetrahedron.
! It uses collapsed coordinates.
!
! Returns:
!   ans : REAL(DFP) - points in the unit tetrahedron,
!     `SHAPE(ans) = [3, N]`
!
! Formula:
!   $$x = \frac{(1 + \xi)(1 - \eta)(1 - \zeta)}{8}, \quad
!     y = \frac{(1 + \eta)(1 - \zeta)}{4}, \quad
!     z = \frac{1 + \zeta}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2UnitTetrahedron_test_1.F90)
!
! See also: [[FromBiUnitHexahedron2UnitTetrahedron_]]

INTERFACE
  MODULE PURE FUNCTION FromBiUnitHexahedron2UnitTetrahedron(xin) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP) :: ans(3, SIZE(xin, 2))
    !! mapped points in the unit tetrahedron
  END FUNCTION FromBiUnitHexahedron2UnitTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-07-09
! summary: Biunit cube to unit tetrahedron without allocation.
!
! Maps points of the biunit hexahedron to the unit tetrahedron.
! It writes the result to `ans` and never allocates.
!
! The routine writes only `ans(1:3, 1:SIZE(xin, 2))`.
! It sets `nrow` to 3 and `ncol` to `SIZE(xin, 2)`.
!
! @note
! `ans` must have at least 3 rows and `SIZE(xin, 2)` columns.
! The routine does not check this.
! @endnote
!
! Formula:
!   $$x = \frac{(1 + \xi)(1 - \eta)(1 - \zeta)}{8}, \quad
!     y = \frac{(1 + \eta)(1 - \zeta)}{4}, \quad
!     z = \frac{1 + \zeta}{2}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/FromBiUnitHexahedron2UnitTetrahedron__test_1.F90)
! - [test 2](|base|MappingUtility/examples/FromBiUnitHexahedron2UnitTetrahedron__test_2.F90)
!
! See also: [[FromBiUnitHexahedron2UnitTetrahedron]]

INTERFACE

  MODULE PURE SUBROUTINE FromBiUnitHexahedron2UnitTetrahedron_(xin, ans, &
                                                               nrow, ncol)
    REAL(DFP), INTENT(IN) :: xin(:, :)
    !! points in the biunit hexahedron, `SHAPE(xin) = [3, N]`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the unit tetrahedron, written to
    !! `ans(1:3, 1:N)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, `nrow = 3` and
    !! `ncol = SIZE(xin, 2)`
  END SUBROUTINE FromBiUnitHexahedron2UnitTetrahedron_
END INTERFACE

!----------------------------------------------------------------------------
!                                                             JacobianLine
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-07
! summary: Jacobian of the map between two lines.
!
! Returns the Jacobian of the affine map from the line `from` to the
! line `to`.
! It is the length of `to` divided by the length of `from`.
!
! The arguments `from` and `to` take these names.
! Only the first letter counts, in any case.
!
! - `"BIUNIT"` is the biunit line, with length 2.
! - `"UNIT"` is the unit line, with length 1.
! - `"LINE"` is the segment from `xij(:, 1)` to `xij(:, 2)`.
!
! The result is 1 if `from` and `to` are the same.
! It is 0 in these cases.
!
! - Only one of `from` and `to` is `"LINE"`, and `xij` is absent.
! - `from` or `to` is any other name.
!
! Changes:
!   - 2026-12-12: Only the first letter of a name counts. The result is
!     0 instead of 1 for other names, and if `xij` is missing.
!
! Returns:
!   ans : REAL(DFP) - Jacobian of the map
!
! Formula:
!   $$J = \frac{\mathrm{length}(\mathrm{to})}
!     {\mathrm{length}(\mathrm{from})}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/JacobianLine_test_1.F90)
! - [test 2](|base|MappingUtility/examples/JacobianLine_test_2.F90)
! - [test 3](|base|MappingUtility/examples/JacobianLine_test_3.F90)
!   short names, for all elements

INTERFACE
  MODULE PURE FUNCTION JacobianLine(from, to, xij) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: from
    !! name of the source line: `"BIUNIT"`, `"UNIT"` or `"LINE"`
    CHARACTER(*), INTENT(IN) :: to
    !! name of the target line: `"BIUNIT"`, `"UNIT"` or `"LINE"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! end points of the general segment, `SHAPE(xij) = [nsd, 2]`.
    !! Needed when `from` or `to` is `"LINE"`
    REAL(DFP) :: ans
    !! Jacobian of the map
  END FUNCTION JacobianLine
END INTERFACE

!----------------------------------------------------------------------------
!                                                         JacobianTriangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-07
! summary: Jacobian of the map between two triangles.
!
! Returns the Jacobian of the affine map from the triangle `from` to
! the triangle `to`.
! It is the area of `to` divided by the area of `from`.
!
! The arguments `from` and `to` take these names.
! Only the first letter counts, in any case.
!
! - `"BIUNIT"` is the biunit triangle, with area 2.
! - `"UNIT"` is the unit triangle, with area 1/2.
! - `"TRIANGLE"` is the triangle with vertices `xij(:, 1:3)`.
!   It can lie in 2D or 3D.
!
! The area has no sign.
! The vertex order of `xij` does not matter.
!
! The result is 1 if `from` and `to` are the same.
! It is 0 in these cases.
!
! - Only one of `from` and `to` is `"TRIANGLE"`, and `xij` is absent.
! - `from` or `to` is any other name.
!
! Changes:
!   - 2026-12-12: Only the first letter of a name counts. The result is
!     0 instead of 1 for other names, and if `xij` is missing.
!
! Returns:
!   ans : REAL(DFP) - Jacobian of the map
!
! Formula:
!   $$J = \frac{\mathrm{area}(\mathrm{to})}{\mathrm{area}(\mathrm{from})}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/JacobianTriangle_test_1.F90)
! - [test 2](|base|MappingUtility/examples/JacobianTriangle_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION JacobianTriangle(from, to, xij) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: from
    !! name of the source triangle: `"BIUNIT"`, `"UNIT"` or
    !! `"TRIANGLE"`
    CHARACTER(*), INTENT(IN) :: to
    !! name of the target triangle: `"BIUNIT"`, `"UNIT"` or
    !! `"TRIANGLE"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the general triangle, `SHAPE(xij) = [nsd, 3]`,
    !! with `nsd` equal to 2 or 3.
    !! Needed when `from` or `to` is `"TRIANGLE"`
    REAL(DFP) :: ans
    !! Jacobian of the map
  END FUNCTION JacobianTriangle
END INTERFACE

!----------------------------------------------------------------------------
!                                                       JacobianQuadrangle
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-07
! summary: Jacobian of the map between two quadrangles.
!
! Returns the area of the quadrangle `to` divided by the area of the
! quadrangle `from`.
! For a parallelogram this is the Jacobian of the bilinear map.
! For a general planar quadrangle it is the mean value of the Jacobian.
!
! The arguments `from` and `to` take these names.
! Only the first letter counts, in any case.
!
! - `"BIUNIT"` is the biunit quadrangle, with area 4.
! - `"UNIT"` is the unit quadrangle, with area 1.
! - `"QUADRANGLE"` is the quadrangle with vertices `xij(:, 1:4)`.
!   It can lie in 2D or 3D.
!
! The area has no sign.
! Give the vertices of `xij` in cyclic order, in either direction.
!
! The result is 1 if `from` and `to` are the same.
! It is 0 in these cases.
!
! - Only one of `from` and `to` is `"QUADRANGLE"`, and `xij` is absent.
! - `from` or `to` is any other name.
!
! Changes:
!   - 2026-12-12: Only the first letter of a name counts. The result is
!     0 instead of 1 for other names, and if `xij` is missing.
!
! Returns:
!   ans : REAL(DFP) - Jacobian of the map
!
! Formula:
!   $$J = \frac{\mathrm{area}(\mathrm{to})}{\mathrm{area}(\mathrm{from})}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/JacobianQuadrangle_test_1.F90)
! - [test 2](|base|MappingUtility/examples/JacobianQuadrangle_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION JacobianQuadrangle(from, to, xij) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: from
    !! name of the source quadrangle: `"BIUNIT"`, `"UNIT"` or
    !! `"QUADRANGLE"`
    CHARACTER(*), INTENT(IN) :: to
    !! name of the target quadrangle: `"BIUNIT"`, `"UNIT"` or
    !! `"QUADRANGLE"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the general quadrangle, `SHAPE(xij) = [nsd, 4]`,
    !! with `nsd` equal to 2 or 3.
    !! Needed when `from` or `to` is `"QUADRANGLE"`
    REAL(DFP) :: ans
    !! Jacobian of the map
  END FUNCTION JacobianQuadrangle
END INTERFACE

!----------------------------------------------------------------------------
!                                                       JacobianTetrahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-07
! summary: Jacobian of the map between two tetrahedrons.
!
! Returns the Jacobian of the affine map from the tetrahedron `from` to
! the tetrahedron `to`.
! It is the volume of `to` divided by the volume of `from`.
!
! The arguments `from` and `to` take these names.
! Only the first letter counts, in any case.
!
! - `"BIUNIT"` is the biunit tetrahedron, with volume 4/3.
! - `"UNIT"` is the unit tetrahedron, with volume 1/6.
! - `"TETRAHEDRON"` is the tetrahedron with vertices `xij(:, 1:4)`.
!
! The volume has no sign.
! The vertex order of `xij` does not matter.
!
! The result is 1 if `from` and `to` are the same.
! It is 0 in these cases.
!
! - Only one of `from` and `to` is `"TETRAHEDRON"`, and `xij` is absent.
! - `from` or `to` is any other name.
!
! Changes:
!   - 2026-12-12: Only the first letter of a name counts. The result is
!     0 instead of 1 for other names, and if `xij` is missing.
!
! Returns:
!   ans : REAL(DFP) - Jacobian of the map
!
! Formula:
!   $$J = \frac{\mathrm{vol}(\mathrm{to})}{\mathrm{vol}(\mathrm{from})}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/JacobianTetrahedron_test_1.F90)
! - [test 2](|base|MappingUtility/examples/JacobianTetrahedron_test_2.F90)

INTERFACE
  MODULE PURE FUNCTION JacobianTetrahedron(from, to, xij) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: from
    !! name of the source tetrahedron: `"BIUNIT"`, `"UNIT"` or
    !! `"TETRAHEDRON"`
    CHARACTER(*), INTENT(IN) :: to
    !! name of the target tetrahedron: `"BIUNIT"`, `"UNIT"` or
    !! `"TETRAHEDRON"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the general tetrahedron, `SHAPE(xij) = [3, 4]`.
    !! Needed when `from` or `to` is `"TETRAHEDRON"`
    REAL(DFP) :: ans
    !! Jacobian of the map
  END FUNCTION JacobianTetrahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                         JacobianHexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-07
! summary: Jacobian of the map between two hexahedrons.
!
! Returns the volume of the hexahedron `to` divided by the volume of the
! hexahedron `from`.
! For a parallelepiped this is the Jacobian of the trilinear map.
! If all faces are planar, it is the mean value of the Jacobian.
! The routine splits each face into two triangles to find the volume.
!
! The arguments `from` and `to` take these names.
! Only the first letter counts, in any case.
!
! - `"BIUNIT"` is the biunit hexahedron, with volume 8.
! - `"UNIT"` is the unit hexahedron, with volume 1.
! - `"HEXAHEDRON"` is the hexahedron with vertices `xij(:, 1:8)`.
!
! The result is 1 if `from` and `to` are the same.
! It is 0 in these cases.
!
! - Only one of `from` and `to` is `"HEXAHEDRON"`, and `xij` is absent.
! - `from` or `to` is any other name.
!
! The volume has no sign.
! The orientation of the vertices in `xij` does not matter.
!
! Changes:
!   - 2026-12-12: Only the first letter of a name counts. The result is
!     0 instead of 1 for other names, and if `xij` is missing.
!   - 2026-12-12: The volume of `xij` has no sign.
!
! Returns:
!   ans : REAL(DFP) - Jacobian of the map
!
! Formula:
!   $$J = \frac{\mathrm{vol}(\mathrm{to})}{\mathrm{vol}(\mathrm{from})}$$
!
! Examples
!
! - [test 1](|base|MappingUtility/examples/JacobianHexahedron_test_1.F90)
! - [test 2](|base|MappingUtility/examples/JacobianHexahedron_test_2.F90)
! - [test 3](|base|MappingUtility/examples/JacobianHexahedron_test_3.F90)
!   vertices with the opposite orientation

INTERFACE
  MODULE PURE FUNCTION JacobianHexahedron(from, to, xij) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: from
    !! name of the source hexahedron: `"BIUNIT"`, `"UNIT"` or
    !! `"HEXAHEDRON"`
    CHARACTER(*), INTENT(IN) :: to
    !! name of the target hexahedron: `"BIUNIT"`, `"UNIT"` or
    !! `"HEXAHEDRON"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the general hexahedron, `SHAPE(xij) = [3, 8]`.
    !! Needed when `from` or `to` is `"HEXAHEDRON"`
    REAL(DFP) :: ans
    !! Jacobian of the map
  END FUNCTION JacobianHexahedron
END INTERFACE

END MODULE MappingUtility
