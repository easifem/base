! This program is a part of EASIFEM library
! Copyright (C) 2020-2021 Vikas Sharma, Ph.D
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
! along with this program.  If not, see <https://www.gnu.org/licenses/>

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Recursive interpolation nodes on lines, triangles and tetrahedra.
!
! This module builds interpolation nodes on the reference line, triangle
! and tetrahedron. The construction is recursive. It starts from a family
! of one-dimensional points chosen by `ipType`.
!
! - `RecursiveNode1D`, `RecursiveNode2D` and `RecursiveNode3D` return
!   the nodes in an allocated array.
! - `RecursiveNode1D_`, `RecursiveNode2D_` and `RecursiveNode3D_` write
!   the nodes into an array that the caller provides.
!
! Each column of the result is one node. By default the coordinates are
! barycentric, so a simplex of dimension `d` has `d + 1` rows. The domains
! `"UNIT"`, `"BIUNIT"` and `"EQUILATERAL"` give `d` rows.
!
! The helpers that map coordinates between domains are private.
!
! @note
! The work arrays are allocated from `order`, so `order` has no upper
! limit.
! @endnote

MODULE RecursiveNodesUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT

IMPLICIT NONE

PRIVATE

PUBLIC :: RecursiveNode1D
PUBLIC :: RecursiveNode2D
PUBLIC :: RecursiveNode3D

PUBLIC :: RecursiveNode1D_
PUBLIC :: RecursiveNode2D_
PUBLIC :: RecursiveNode3D_

!----------------------------------------------------------------------------
!                                                           RecursiveNode1D
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns recursive interpolation nodes on a line.
!
! Returns the nodes of order `order` on the reference line.
! Each column of `ans` is one node.
! The number of nodes is `order + 1`.
!
! `ipType` selects the family of one-dimensional points that the
! construction starts from.
! `alpha`, `beta` and `lambda` are the parameters of the Jacobi and
! ultraspherical families. They have no default values.
! The Jacobi families need `alpha` and `beta`. The ultraspherical families
! need `lambda`. The other families ignore them.
! For another `ipType` (for example `GaussLegendreRadau`) or a missing
! parameter, the routine prints an error and returns no nodes, as for an
! unknown `domain`.
!
! `domain` selects the coordinates of the nodes.
!
! - `"BARYCENTRIC"` (default) gives two rows.
! - `"UNIT"` gives one row on (0, 1).
! - `"BIUNIT"` gives one row on (-1, 1).
! - `"EQUILATERAL"` gives the same row as `"BIUNIT"`.
!
! Only the first two letters of `domain` count, and case does not
! matter. For an unknown name the routine prints an error and returns a
! 0 by 0 array.
!
! Returns:
!   ans : REAL(DFP) - nodes, one per column
!
! Formula:
!   $$ N = \binom{p+d}{d}, \quad p = \mathrm{order}, \; d = 1 $$
!
! Examples
!
! - [test 1](|base|Polynomial/examples/RecursiveNode1D_test_1.F90)
! - [test 2](|base|Polynomial/examples/RecursiveNode1D_test_2.F90)
! - [test 3](|base|Polynomial/examples/RecursiveNode1D_test_3.F90)
!   order 120
! - [test 4](|base|Polynomial/examples/RecursiveNode1D_test_4.F90)
!   mixed case and unknown domain names
! - [test 5](|base|Polynomial/examples/RecursiveNode1D_test_5.F90)
!   unsupported `ipType` and missing parameters
!
! See also: [[RecursiveNode1D_]], [[RecursiveNode2D]]

INTERFACE
  MODULE FUNCTION RecursiveNode1D(order, ipType, domain, alpha, beta, &
                                  lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the nodes, 0 or larger
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of the one-dimensional points: `Equidistance`,
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussChebyshev`,
    !! `GaussChebyshevLobatto`, `GaussJacobi`, `GaussJacobiLobatto`,
    !! `GaussUltraspherical` or `GaussUltrasphericalLobatto`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodes, one per column
    !! `SIZE(ans, 1)` is 2 for `"BARYCENTRIC"` and 1 otherwise
    !! `SIZE(ans, 2)` is the number of nodes
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
    !! `"BARYCENTRIC"` (default), `"UNIT"`, `"BIUNIT"` or `"EQUILATERAL"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END FUNCTION RecursiveNode1D
END INTERFACE

!----------------------------------------------------------------------------
!                                                           RecursiveNode1D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes recursive interpolation nodes on a line into `ans`.
!
! Writes the nodes of order `order` on the reference line into `ans`.
! Each column is one node.
! The number of nodes is `order + 1`.
! This routine never allocates `ans`.
! It sets `nrow` and `ncol`. The result is in `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! `ipType` selects the family of one-dimensional points that the
! construction starts from.
! `alpha`, `beta` and `lambda` are the parameters of the Jacobi and
! ultraspherical families. They have no default values.
! The Jacobi families need `alpha` and `beta`. The ultraspherical families
! need `lambda`. The other families ignore them.
! For another `ipType` (for example `GaussLegendreRadau`) or a missing
! parameter, the routine prints an error and returns no nodes, as for an
! unknown `domain`.
!
! `domain` selects the coordinates of the nodes.
!
! - `"BARYCENTRIC"` (default) gives two rows.
! - `"UNIT"` gives one row on (0, 1).
! - `"BIUNIT"` gives one row on (-1, 1).
! - `"EQUILATERAL"` gives the same row as `"BIUNIT"`.
!
! Only the first two letters of `domain` count, and case does not
! matter. For an unknown name the routine prints an error, sets `nrow`
! and `ncol` to 0 and writes nothing.
!
! @warning
! `ans` must hold at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Formula:
!   $$ N = \binom{p+d}{d}, \quad p = \mathrm{order}, \; d = 1 $$
!
! Examples
!
! - [test 1](|base|Polynomial/examples/RecursiveNode1D__test_1.F90)
! - [test 2](|base|Polynomial/examples/RecursiveNode1D__test_2.F90)
!   mixed case and unknown domain names
!
! See also: [[RecursiveNode1D]], [[RecursiveNode2D_]]

INTERFACE
  MODULE SUBROUTINE RecursiveNode1D_(order, ipType, domain, alpha, beta, &
                                     lambda, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the nodes, 0 or larger
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of the one-dimensional points: `Equidistance`,
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussChebyshev`,
    !! `GaussChebyshevLobatto`, `GaussJacobi`, `GaussJacobiLobatto`,
    !! `GaussUltraspherical` or `GaussUltrasphericalLobatto`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! nodes, one per column
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is 2 for `"BARYCENTRIC"` and 1 otherwise
    !! `ncol` is the number of nodes
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
    !! `"BARYCENTRIC"` (default), `"UNIT"`, `"BIUNIT"` or `"EQUILATERAL"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE RecursiveNode1D_
END INTERFACE

!----------------------------------------------------------------------------
!                                                            RecursiveNode2D
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns recursive interpolation nodes on a triangle.
!
! Returns the nodes of order `order` on the reference triangle.
! Each column of `ans` is one node.
! The number of nodes is `(order + 1) * (order + 2) / 2`.
!
! `ipType` selects the family of one-dimensional points that the
! construction starts from.
! `alpha`, `beta` and `lambda` are the parameters of the Jacobi and
! ultraspherical families. They have no default values.
! The Jacobi families need `alpha` and `beta`. The ultraspherical families
! need `lambda`. The other families ignore them.
! For another `ipType` (for example `GaussLegendreRadau`) or a missing
! parameter, the routine prints an error and returns no nodes, as for an
! unknown `domain`.
!
! `domain` selects the coordinates of the nodes.
!
! - `"BARYCENTRIC"` (default) gives three rows.
! - `"UNIT"`, `"BIUNIT"` and `"EQUILATERAL"` give two rows.
!
! The equilateral triangle has side 2 and its centroid at the origin.
!
! Only the first two letters of `domain` count, and case does not
! matter. For an unknown name the routine prints an error and returns a
! 0 by 0 array.
!
! Returns:
!   ans : REAL(DFP) - nodes, one per column
!
! Formula:
!   $$ N = \binom{p+d}{d}, \quad p = \mathrm{order}, \; d = 2 $$
!
! Examples
!
! - [test 1](|base|Polynomial/examples/RecursiveNode2D_test_1.F90)
! - [test 2](|base|Polynomial/examples/RecursiveNode2D_test_2.F90)
! - [test 3](|base|Polynomial/examples/RecursiveNode2D_test_3.F90)
!   order 100
!
! See also: [[RecursiveNode2D_]], [[RecursiveNode1D]], [[RecursiveNode3D]]

INTERFACE
  MODULE FUNCTION RecursiveNode2D(order, ipType, domain, alpha, beta, &
                                  lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the nodes, 0 or larger
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of the one-dimensional points: `Equidistance`,
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussChebyshev`,
    !! `GaussChebyshevLobatto`, `GaussJacobi`, `GaussJacobiLobatto`,
    !! `GaussUltraspherical` or `GaussUltrasphericalLobatto`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodes, one per column
    !! `SIZE(ans, 1)` is 3 for `"BARYCENTRIC"` and 2 otherwise
    !! `SIZE(ans, 2)` is the number of nodes
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
    !! `"BARYCENTRIC"` (default), `"UNIT"`, `"BIUNIT"` or `"EQUILATERAL"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END FUNCTION RecursiveNode2D
END INTERFACE

!----------------------------------------------------------------------------
!                                                          RecursiveNode2D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes recursive interpolation nodes on a triangle into `ans`.
!
! Writes the nodes of order `order` on the reference triangle into `ans`.
! Each column is one node.
! The number of nodes is `(order + 1) * (order + 2) / 2`.
! This routine never allocates `ans`.
! It sets `nrow` and `ncol`. The result is in `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! `ipType` selects the family of one-dimensional points that the
! construction starts from.
! `alpha`, `beta` and `lambda` are the parameters of the Jacobi and
! ultraspherical families. They have no default values.
! The Jacobi families need `alpha` and `beta`. The ultraspherical families
! need `lambda`. The other families ignore them.
! For another `ipType` (for example `GaussLegendreRadau`) or a missing
! parameter, the routine prints an error and returns no nodes, as for an
! unknown `domain`.
!
! `domain` selects the coordinates of the nodes.
!
! - `"BARYCENTRIC"` (default) gives three rows.
! - `"UNIT"`, `"BIUNIT"` and `"EQUILATERAL"` give two rows.
!
! The equilateral triangle has side 2 and its centroid at the origin.
!
! Only the first two letters of `domain` count, and case does not
! matter. For an unknown name the routine prints an error, sets `nrow`
! and `ncol` to 0 and writes nothing.
!
! @warning
! `ans` must hold at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Formula:
!   $$ N = \binom{p+d}{d}, \quad p = \mathrm{order}, \; d = 2 $$
!
! Examples
!
! - [test 1](|base|Polynomial/examples/RecursiveNode2D__test_1.F90)
! - [test 2](|base|Polynomial/examples/RecursiveNode2D__test_2.F90)
!   equilateral domain, extra columns stay unchanged
!
! See also: [[RecursiveNode2D]], [[RecursiveNode1D_]], [[RecursiveNode3D_]]

INTERFACE
  MODULE SUBROUTINE RecursiveNode2D_(order, ipType, ans, nrow, ncol, &
                                     domain, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the nodes, 0 or larger
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of the one-dimensional points: `Equidistance`,
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussChebyshev`,
    !! `GaussChebyshevLobatto`, `GaussJacobi`, `GaussJacobiLobatto`,
    !! `GaussUltraspherical` or `GaussUltrasphericalLobatto`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! nodes, one per column
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is 3 for `"BARYCENTRIC"` and 2 otherwise
    !! `ncol` is the number of nodes
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
    !! `"BARYCENTRIC"` (default), `"UNIT"`, `"BIUNIT"` or `"EQUILATERAL"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE RecursiveNode2D_
END INTERFACE

!----------------------------------------------------------------------------
!                                                            RecursiveNode3D
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns recursive interpolation nodes on a tetrahedron.
!
! Returns the nodes of order `order` on the reference tetrahedron.
! Each column of `ans` is one node.
! The number of nodes is `(order + 1) * (order + 2) * (order + 3) / 6`.
!
! `ipType` selects the family of one-dimensional points that the
! construction starts from.
! `alpha`, `beta` and `lambda` are the parameters of the Jacobi and
! ultraspherical families. They have no default values.
! The Jacobi families need `alpha` and `beta`. The ultraspherical families
! need `lambda`. The other families ignore them.
! For another `ipType` (for example `GaussLegendreRadau`) or a missing
! parameter, the routine prints an error and returns no nodes, as for an
! unknown `domain`.
!
! Each node is a weighted mean of triangle nodes. The weights are the
! first barycentric coordinates of the 1D recursive nodes of the same
! order, as for the triangle. So the weights are the same in 2D and 3D,
! also for families that are not symmetric (Jacobi with
! `alpha /= beta`).
!
! `domain` selects the coordinates of the nodes.
!
! - `"BARYCENTRIC"` (default) gives four rows.
! - `"UNIT"`, `"BIUNIT"` and `"EQUILATERAL"` give three rows.
!
! The equilateral tetrahedron has side 2 and its centroid at the origin.
!
! Only the first two letters of `domain` count, and case does not
! matter. For an unknown name the routine prints an error and returns a
! 0 by 0 array.
!
! Returns:
!   ans : REAL(DFP) - nodes, one per column
!
! Formula:
!   $$ N = \binom{p+d}{d}, \quad p = \mathrm{order}, \; d = 3 $$
!
! Examples
!
! - [test 1](|base|Polynomial/examples/RecursiveNode3D_test_1.F90)
! - [test 2](|base|Polynomial/examples/RecursiveNode3D_test_2.F90)
! - [test 3](|base|Polynomial/examples/RecursiveNode3D_test_3.F90)
!   order 26
! - [test 4](|base|Polynomial/examples/RecursiveNode3D_test_4.F90)
!   Jacobi points with `alpha /= beta`, weights as in 2D
!
! See also: [[RecursiveNode3D_]], [[RecursiveNode2D]]

INTERFACE
  MODULE FUNCTION RecursiveNode3D(order, ipType, domain, alpha, beta, &
                                  lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the nodes, 0 or larger
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of the one-dimensional points: `Equidistance`,
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussChebyshev`,
    !! `GaussChebyshevLobatto`, `GaussJacobi`, `GaussJacobiLobatto`,
    !! `GaussUltraspherical` or `GaussUltrasphericalLobatto`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodes, one per column
    !! `SIZE(ans, 1)` is 4 for `"BARYCENTRIC"` and 3 otherwise
    !! `SIZE(ans, 2)` is the number of nodes
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
    !! `"BARYCENTRIC"` (default), `"UNIT"`, `"BIUNIT"` or `"EQUILATERAL"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END FUNCTION RecursiveNode3D
END INTERFACE

!----------------------------------------------------------------------------
!                                                          RecursiveNode3D_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes recursive interpolation nodes on a tetrahedron into `ans`.
!
! Writes the nodes of order `order` on the reference tetrahedron into
! `ans`. Each column is one node.
! The number of nodes is `(order + 1) * (order + 2) * (order + 3) / 6`.
! This routine never allocates `ans`.
! It sets `nrow` and `ncol`. The result is in `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! `ipType` selects the family of one-dimensional points that the
! construction starts from.
! `alpha`, `beta` and `lambda` are the parameters of the Jacobi and
! ultraspherical families. They have no default values.
! The Jacobi families need `alpha` and `beta`. The ultraspherical families
! need `lambda`. The other families ignore them.
! For another `ipType` (for example `GaussLegendreRadau`) or a missing
! parameter, the routine prints an error and returns no nodes, as for an
! unknown `domain`.
!
! `domain` selects the coordinates of the nodes.
!
! - `"BARYCENTRIC"` (default) gives four rows.
! - `"UNIT"`, `"BIUNIT"` and `"EQUILATERAL"` give three rows.
!
! The equilateral tetrahedron has side 2 and its centroid at the origin.
!
! Only the first two letters of `domain` count, and case does not
! matter. For an unknown name the routine prints an error, sets `nrow`
! and `ncol` to 0 and writes nothing.
!
! @warning
! `ans` must hold at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! Formula:
!   $$ N = \binom{p+d}{d}, \quad p = \mathrm{order}, \; d = 3 $$
!
! Examples
!
! - [test 1](|base|Polynomial/examples/RecursiveNode3D__test_1.F90)
! - [test 2](|base|Polynomial/examples/RecursiveNode3D__test_2.F90)
!   equilateral domain, extra columns stay unchanged
!
! See also: [[RecursiveNode3D]], [[RecursiveNode2D_]]

INTERFACE
  MODULE SUBROUTINE RecursiveNode3D_(order, ipType, ans, nrow, ncol, &
                                     domain, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the nodes, 0 or larger
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of the one-dimensional points: `Equidistance`,
    !! `GaussLegendre`, `GaussLegendreLobatto`, `GaussChebyshev`,
    !! `GaussChebyshevLobatto`, `GaussJacobi`, `GaussJacobiLobatto`,
    !! `GaussUltraspherical` or `GaussUltrasphericalLobatto`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! nodes, one per column
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is 4 for `"BARYCENTRIC"` and 3 otherwise
    !! `ncol` is the number of nodes
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domain
    !! `"BARYCENTRIC"` (default), `"UNIT"`, `"BIUNIT"` or `"EQUILATERAL"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE RecursiveNode3D_
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   ToUnit
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Converts node coordinates from a domain to the unit simplex.
!
! Returns the nodes `x` in unit coordinates.
! Each column of `x` is one node.
!
! `domain` names the coordinates of `x`. Only the first two letters
! count, and case does not matter.
!
! - `"UNIT"`: `x` has `d` rows. The result equals `x`.
! - `"BIUNIT"`: `x` has `d` rows on (-1, 1). Each value `v` becomes
!   `(v + 1) / 2`.
! - `"BARYCENTRIC"`: `x` has `d + 1` rows. The result drops the last row.
! - `"EQUILATERAL"`: `x` has `d` rows on the equilateral simplex.
!
! The result has `d` rows and `SIZE(x, 2)` columns.
!
! @note
! For an unknown or too short `domain` the result is a 0 by 0 array.
! The routine is pure, so it prints no message.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - nodes in unit coordinates, one per column
!
! See also: [[ToUnit_]], [[FromUnit]], [[Coord_Map]]

INTERFACE
  MODULE PURE FUNCTION ToUnit(x, domain) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! nodes in `domain`, one per column
    CHARACTER(*), INTENT(IN) :: domain
    !! `"UNIT"`, `"BIUNIT"`, `"BARYCENTRIC"` or `"EQUILATERAL"`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodes in unit coordinates, one per column
  END FUNCTION ToUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                                   ToUnit_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Writes node coordinates in the unit simplex into `ans`.
!
! Converts the nodes `x` from `domain` to unit coordinates.
! Each column of `x` is one node.
! This routine never allocates `ans`.
! It sets `nrow` and `ncol`. The result is in `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! `domain` names the coordinates of `x`. Only the first two letters
! count, and case does not matter.
!
! - `"UNIT"`: `x` has `d` rows. `ans` equals `x`.
! - `"BIUNIT"`: `x` has `d` rows on (-1, 1). Each value `v` becomes
!   `(v + 1) / 2`.
! - `"BARYCENTRIC"`: `x` has `d + 1` rows. `ans` drops the last row.
! - `"EQUILATERAL"`: `x` has `d` rows on the equilateral simplex.
!
! @warning
! `ans` must hold at least `nrow` rows and `ncol` columns. The routine
! does not check this.
! @endwarning
!
! @note
! For an unknown or too short `domain` the routine sets `nrow` and
! `ncol` to 0 and writes nothing. It is pure, so it prints no message.
! @endnote
!
! See also: [[ToUnit]], [[FromUnit_]], [[Coord_Map_]]

INTERFACE
  MODULE PURE SUBROUTINE ToUnit_(x, domain, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! nodes in `domain`, one per column
    CHARACTER(*), INTENT(IN) :: domain
    !! `"UNIT"`, `"BIUNIT"`, `"BARYCENTRIC"` or `"EQUILATERAL"`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! nodes in unit coordinates, one per column
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is `d`, the dimension of the simplex
    !! `ncol` is `SIZE(x, 2)`
  END SUBROUTINE ToUnit_
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  FromUnit
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Converts node coordinates from the unit simplex to a domain.
!
! Returns the nodes `x`, given in unit coordinates, in `domain`.
! Each column of `x` is one node, and `x` has `d` rows.
!
! `domain` names the coordinates of the result. Only the first two
! letters count, and case does not matter.
!
! - `"UNIT"`: the result equals `x`.
! - `"BIUNIT"`: each value `v` becomes `2 * v - 1`.
! - `"BARYCENTRIC"`: the result has one more row. The last row is one
!   minus the sum of the rows of `x`.
! - `"EQUILATERAL"`: the result has `d` rows on the equilateral simplex.
!
! @note
! For an unknown or too short `domain` the result is a 0 by 0 array.
! The routine is pure, so it prints no message.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - nodes in `domain`, one per column
!
! See also: [[FromUnit_]], [[ToUnit]], [[Coord_Map]]

INTERFACE
  MODULE PURE FUNCTION FromUnit(x, domain) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! nodes in unit coordinates, one per column, `d` rows
    CHARACTER(*), INTENT(IN) :: domain
    !! `"UNIT"`, `"BIUNIT"`, `"BARYCENTRIC"` or `"EQUILATERAL"`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodes in `domain`, one per column
  END FUNCTION FromUnit
END INTERFACE

!----------------------------------------------------------------------------
!                                                                  FromUnit_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Writes node coordinates in a domain, from the unit simplex.
!
! Converts the nodes `x` from unit coordinates to `domain`.
! Each column of `x` is one node, and `x` has `d` rows.
! This routine never allocates `ans`.
! It sets `nrow` and `ncol`. The result is in `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! `domain` names the coordinates of `ans`. Only the first two letters
! count, and case does not matter.
!
! - `"UNIT"`: `ans` equals `x`.
! - `"BIUNIT"`: each value `v` becomes `2 * v - 1`.
! - `"BARYCENTRIC"`: `ans` has one more row. The last row is one minus
!   the sum of the rows of `x`.
! - `"EQUILATERAL"`: `ans` has `d` rows on the equilateral simplex.
!
! @warning
! `ans` must hold at least `nrow` rows and `ncol` columns. For
! `"BARYCENTRIC"`, `nrow` is `d + 1`. The routine does not check this.
! @endwarning
!
! @note
! For an unknown or too short `domain` the routine sets `nrow` and
! `ncol` to 0 and writes nothing. It is pure, so it prints no message.
! @endnote
!
! See also: [[FromUnit]], [[ToUnit_]], [[Coord_Map_]]

INTERFACE
  MODULE PURE SUBROUTINE FromUnit_(x, domain, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! nodes in unit coordinates, one per column, `d` rows
    CHARACTER(*), INTENT(IN) :: domain
    !! `"UNIT"`, `"BIUNIT"`, `"BARYCENTRIC"` or `"EQUILATERAL"`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! nodes in `domain`, one per column
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is `d + 1` for `"BARYCENTRIC"` and `d` otherwise
    !! `ncol` is `SIZE(x, 2)`
  END SUBROUTINE FromUnit_
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Unit2Equilateral
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Maps unit simplex coordinates to equilateral ones, in place.
!
! Overwrites the first `d` rows of `x` with equilateral coordinates.
! Each column of `x` is one node.
! On entry, the rows hold coordinates on the unit simplex.
!
! The map is linear and keeps the origin fixed. It gives a simplex of
! side 1 and does not move its centroid to the origin.
! It does nothing when `d` is 1 or less.
!
! See also: [[Equilateral2Unit]], [[FromUnit_]]

INTERFACE
  MODULE RECURSIVE PURE SUBROUTINE Unit2Equilateral(d, x)
    INTEGER(I4B), INTENT(IN) :: d
    !! dimension of the simplex, the number of rows to convert
    REAL(DFP), INTENT(INOUT) :: x(:, :)
    !! nodes, one per column
    !! input is in unit coordinates, output is equilateral
    !! only rows `1:d` change, `SIZE(x, 1)` must be at least `d`
  END SUBROUTINE Unit2Equilateral
END INTERFACE

!----------------------------------------------------------------------------
!                                                          Equilateral2Unit
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Maps equilateral coordinates to unit simplex ones, in place.
!
! Overwrites the first `d` rows of `x` with unit simplex coordinates.
! Each column of `x` is one node.
! On entry, the rows hold equilateral coordinates.
! This is the inverse of [[Unit2Equilateral]].
!
! The map is linear and keeps the origin fixed. The input simplex has
! side 1. It does nothing when `d` is 1 or less.
!
! See also: [[Unit2Equilateral]], [[ToUnit_]]

INTERFACE
  MODULE RECURSIVE PURE SUBROUTINE Equilateral2Unit(d, x)
    INTEGER(I4B), INTENT(IN) :: d
    !! dimension of the simplex, the number of rows to convert
    REAL(DFP), INTENT(INOUT) :: x(:, :)
    !! nodes, one per column
    !! input is equilateral, output is in unit coordinates
    !! only rows `1:d` change, `SIZE(x, 1)` must be at least `d`
  END SUBROUTINE Equilateral2Unit
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Coord_Map
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Converts node coordinates from one domain to another.
!
! Returns the nodes `x`, given in the domain `from`, in the domain `to`.
! Each column of `x` is one node.
!
! The names `from` and `to` can be `"UNIT"`, `"BIUNIT"`, `"BARYCENTRIC"`
! or `"EQUILATERAL"`. Only the first two letters count, and case does
! not matter.
!
! The routine converts `x` to unit coordinates first. Then it converts
! the result to `to`. The number of rows of `x` must suit `from`: it is
! `d + 1` for `"BARYCENTRIC"` and `d` otherwise.
!
! Returns:
!   ans : REAL(DFP) - nodes in the domain `to`, one per column
!
! See also: [[Coord_Map_]], [[ToUnit]], [[FromUnit]]

INTERFACE
  MODULE PURE FUNCTION Coord_Map(x, from, to) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! nodes in the domain `from`, one per column
    CHARACTER(*), INTENT(IN) :: from
    !! domain of `x`
    CHARACTER(*), INTENT(IN) :: to
    !! domain of `ans`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! nodes in the domain `to`, one per column
  END FUNCTION Coord_Map
END INTERFACE

!----------------------------------------------------------------------------
!                                                                 Coord_Map_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-11-25
! summary: Writes node coordinates converted to another domain into `ans`.
!
! Converts the nodes `x` from the domain `from` to the domain `to`.
! Each column of `x` is one node.
! This routine never allocates `ans`.
! It sets `nrow` and `ncol`. The result is in `ans(1:nrow, 1:ncol)`.
! Other entries of `ans` stay unchanged.
!
! The names `from` and `to` can be `"UNIT"`, `"BIUNIT"`, `"BARYCENTRIC"`
! or `"EQUILATERAL"`. Only the first two letters count, and case does
! not matter. An unknown name gives `ncol` equal to 0.
!
! @warning
! `ans` must hold at least `nrow` rows and `ncol` columns. For `to` equal
! to `"BARYCENTRIC"`, `nrow` is one more than the dimension of the
! simplex. The routine does not check this.
! @endwarning
!
! See also: [[Coord_Map]], [[ToUnit_]], [[FromUnit_]]

INTERFACE
  MODULE PURE SUBROUTINE Coord_Map_(x, from, to, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! nodes in the domain `from`, one per column
    CHARACTER(*), INTENT(IN) :: from
    !! domain of `x`
    CHARACTER(*), INTENT(IN) :: to
    !! domain of `ans`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! nodes in the domain `to`, one per column
    !! active part is `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `ncol` is `SIZE(x, 2)`
  END SUBROUTINE Coord_Map_
END INTERFACE

END MODULE RecursiveNodesUtility
