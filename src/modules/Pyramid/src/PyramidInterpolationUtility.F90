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

MODULE PyramidInterpolationUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE
PUBLIC :: LagrangeDegree_Pyramid
PUBLIC :: LagrangeDOF_Pyramid
PUBLIC :: LagrangeInDOF_Pyramid
PUBLIC :: EquidistanceInPoint_Pyramid
PUBLIC :: EquidistancePoint_Pyramid
PUBLIC :: EquidistancePoint_Pyramid_
PUBLIC :: InterpolationPoint_Pyramid
PUBLIC :: InterpolationPoint_Pyramid_
PUBLIC :: LagrangeCoeff_Pyramid
PUBLIC :: LagrangeCoeff_Pyramid_
PUBLIC :: QuadratureNumber_Pyramid
PUBLIC :: QuadraturePoint_Pyramid
PUBLIC :: QuadraturePoint_Pyramid_
PUBLIC :: TensorQuadraturePoint_Pyramid
PUBLIC :: RefElemDomain_Pyramid
PUBLIC :: LagrangeEvalAll_Pyramid
PUBLIC :: LagrangeEvalAll_Pyramid_
PUBLIC :: LagrangeGradientEvalAll_Pyramid
PUBLIC :: LagrangeGradientEvalAll_Pyramid_
PUBLIC :: EdgeConnectivity_Pyramid
PUBLIC :: FacetConnectivity_Pyramid
PUBLIC :: GetTotalDOF_Pyramid
PUBLIC :: GetTotalInDOF_Pyramid
PUBLIC :: OrthogonalBasis_Pyramid
PUBLIC :: OrthogonalBasis_Pyramid_
PUBLIC :: OrthogonalBasisGradient_Pyramid
PUBLIC :: OrthogonalBasisGradient_Pyramid_

INTEGER(I4B), PARAMETER :: CONST_tNODES = 5
INTEGER(I4B), PARAMETER :: CONST_tFACES = 5
INTEGER(I4B), PARAMETER :: CONST_tEDGES = 8
INTEGER(I4B), PARAMETER :: CONST_XIDIM = 3
INTEGER(I4B), PARAMETER :: CONST_MAX_NODES_FACE = 4
INTEGER(I4B), PARAMETER :: CONST_MIN_NODES_FACE = 3

!----------------------------------------------------------------------------
!                                                      GetTotalDOF_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the total number of DOF of a Pyramid.
!
! This function returns the number of degrees of freedom of the given
! `order` on a Pyramid. It counts the DOF on the vertices, edges, faces
! and inside.
!
! The result uses the Lagrange formula. It does not depend on
! `baseContinuity` and `baseInterpolation`.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeDOF_Pyramid_test_1.F90)
!
! See also: [[GetTotalInDOF_Pyramid]], [[LagrangeDOF_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION GetTotalDOF_Pyramid(order, baseContinuity, &
                                           baseInterpolation) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, such as "H1"; not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis family, such as "Lagrange"; not used
    INTEGER(I4B) :: ans
    !! total number of DOF
  END FUNCTION GetTotalDOF_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetTotalInDOF_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of DOF strictly inside a Pyramid.
!
! This function counts the degrees of freedom of the given `order` that
! lie inside the Pyramid. DOF on its vertices, edges and faces are not
! counted.
!
! The result uses the Lagrange formula. It does not depend on
! `baseContinuity` and `baseInterpolation`.
! The result is 0 for `order` 2 or less.
!
! Changes:
!   - 2026-12-10: Returns 0 instead of -1 for `order` 0
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeDOF_Pyramid_test_1.F90)
! - [test 1](|base|Pyramid/examples/LagrangeInDOF_Pyramid_test_1.F90)
!   with order 0
!
! See also: [[GetTotalDOF_Pyramid]], [[LagrangeInDOF_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION GetTotalInDOF_Pyramid(order, baseContinuity, &
                                             baseInterpolation) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, such as "H1"; not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis family, such as "Lagrange"; not used
    INTEGER(I4B) :: ans
    !! number of DOF inside the Pyramid
  END FUNCTION GetTotalInDOF_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                               EdgeConnectivity_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-07
! summary: Returns the edge connectivity of a Pyramid.
!
! This function returns the two vertex numbers of each of the 8 edges.
! Column `j` of `ans` holds the vertices of edge `j`.
! Vertex numbers start at 1.
!
! The result does not depend on `baseInterpol` and `baseContinuity`.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/GetEdgeConnectivity_Pyramid_test_1.F90)
!
! See also: [[FacetConnectivity_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION EdgeConnectivity_Pyramid( &
    & baseInterpol,  &
    & baseContinuity) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! basis family, such as "Lagrange"; not used
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, such as "H1"; not used
    INTEGER(I4B) :: ans(2, CONST_tEDGES)
    !! `ans(:, j)` holds the two vertex numbers of edge `j`
  END FUNCTION EdgeConnectivity_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                               FacetConnectivity_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-10
! summary: Returns the facet connectivity of a Pyramid.
!
! This function returns, for each of the 5 facets, the number of
! vertices, the element type and the vertex numbers.
! Facet 1 is the quadrangle base. Facets 2 to 5 are triangles.
! Vertex numbers start at 1.
!
! The result does not depend on `baseInterpol` and `baseContinuity`.
!
! Unused entries in a column are 0.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/GetFaceConnectivity_Pyramid_test_1.F90)
!
! See also: [[EdgeConnectivity_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION FacetConnectivity_Pyramid( &
    & baseInterpol, &
    & baseContinuity) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! basis family, such as "Lagrange"; not used
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis, such as "H1"; not used
    INTEGER(I4B) :: ans(2 + CONST_MAX_NODES_FACE, CONST_tFACES)
    !! `ans(1, iface)` is the number of vertices of facet `iface`
    !! `ans(2, iface)` is the integer name of the facet element
    !! `ans(3:2+ans(1,iface), iface)` are the vertex numbers
  END FUNCTION FacetConnectivity_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                     RefElemDomain_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-03
! summary: Returns the domain of the reference Pyramid as a string.
!
! The result is `"BIUNIT"` for every continuity and every basis family.
!
! The base of the biunit pyramid is the square `[-1, 1]` by `[-1, 1]` at
! `z = 0`. The apex is `(0, 0, 1)`.
! [[RefCoord_Pyramid]] returns these vertices.
!
! Changes:
!   - 2026-12-10: Returns an empty string
!   - 2026-12-22: Implemented. Returns `"BIUNIT"`.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/RefElemDomain_Pyramid_test_1.F90)

INTERFACE
  MODULE FUNCTION RefElemDomain_Pyramid(baseContinuity, baseInterpol) &
    & RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity (conformity) of the basis functions, not used
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! Basis function family for interpolation, not used
    TYPE(String) :: ans
    !! Domain of the reference Pyramid, always `"BIUNIT"`
  END FUNCTION RefElemDomain_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                     LagrangeDegree_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns an empty table, a Pyramid has no monomial degrees.
!
! For other elements this table lists the exponents of the monomials that
! span the Lagrange space. The Lagrange functions of a Pyramid are not
! polynomials, so there is no such table.
!
! For example, the space of order 1 has the functions 1, x, y, z and
! `x * y / (1 - z)` on the biunit Pyramid. The monomial `x * y` is not
! linear on the triangular faces. An element with it does not match a
! neighbouring tetrahedron.
!
! Changes:
!   - 2026-12-22: Returns an empty array instead of an unallocated one.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeDegree_Pyramid_test_1.F90)
!
! See also: [[LagrangeDOF_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION LagrangeDegree_Pyramid(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, not used
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! empty table, 0 rows and 3 columns
  END FUNCTION LagrangeDegree_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                       LagrangeDOF_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the total number of Lagrange DOF of a Pyramid.
!
! This function returns the number of degrees of freedom of a Lagrange
! polynomial of the given `order` on a Pyramid. It counts the DOF on
! the vertices, edges, faces and inside.
!
! Formula:
!   $$ \frac{(p+1)(p+2)(2p+3)}{6} $$
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeDOF_Pyramid_test_1.F90)
!
! See also: [[LagrangeInDOF_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION LagrangeDOF_Pyramid(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, `p` in the formula
    INTEGER(I4B) :: ans
    !! total number of DOF
  END FUNCTION LagrangeDOF_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                     LagrangeInDOF_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of Lagrange DOF strictly inside a Pyramid.
!
! This function counts the degrees of freedom of a Lagrange polynomial
! of the given `order` that lie inside the Pyramid. DOF on its vertices,
! edges and faces are not counted.
!
! The result is 0 for `order` 2 or less.
! The formula holds for `order` 1 and above.
!
! Changes:
!   - 2026-12-10: Returns 0 instead of -1 for `order` 0
!
! Formula:
!   $$ \frac{(p-1)(p-2)(2p-3)}{6} $$
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeInDOF_Pyramid_test_1.F90)
!
! See also: [[LagrangeDOF_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION LagrangeInDOF_Pyramid(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, `p` in the formula
    INTEGER(I4B) :: ans
    !! number of DOF inside the Pyramid
  END FUNCTION LagrangeInDOF_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                           EquidistanceInPoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the equidistant points strictly inside a Pyramid.
!
! This function will return the uniformly spaced points that lie
! inside the Pyramid. It will skip points on the edges and faces.
!
! These are the last `LagrangeInDOF_Pyramid(order)` points of
! [[EquidistancePoint_Pyramid]], in the same order.
! Below order 3 the result has no columns.
!
! Changes:
!   - 2026-12-10: Returns an empty array instead of an unallocated one
!   - 2026-12-22: Implemented. It always returned no columns before.
!
! Examples
!
! - [test 2](|base|Pyramid/examples/EquidistancePoint_Pyramid_test_2.F90)
!
! See also: [[EquidistancePoint_Pyramid]], [[LagrangeInDOF_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION EquidistanceInPoint_Pyramid(order, xij) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates in $x_{iJ}$ format
    !! number of rows = nsd
    !! number of cols = 5
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! returned coordinates in $x_{iJ}$ format
  END FUNCTION EquidistanceInPoint_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Returns the equidistant nodal coordinates of a Pyramid.
!
! This function allocates `ans` for a Pyramid of the given `order`.
! It spreads the nodes uniformly.
! The coordinates are in $x_{iJ}$ format, one column per node.
! The number of rows is `SIZE(xij, 1)`, or 3 without `xij`. The number of
! columns is
! `LagrangeDOF_Pyramid(order)`.
!
! The points are listed in the VEFC layout:
!
! 1. the 5 vertices,
! 2. the nodes inside the 8 edges, in the order of
!    [[EdgeConnectivity_Pyramid]]; each edge runs from its first to its
!    second vertex,
! 3. the nodes inside the 5 faces, in the order of
!    [[FacetConnectivity_Pyramid]]: first the base, then the four
!    triangles. Each face lists its nodes in the VEFC layout of a
!    quadrangle or a triangle with the vertices of the face,
! 4. the nodes inside the cell, layer by layer from the base; each layer
!    uses the VEFC layout of a quadrangle that starts at vertex 1.
!
! Up to order 2 this is the Gmsh numbering (`Pyramid5`, `Pyramid14`).
!
! The nodes lie in `order + 1` layers parallel to the base. Layer `k` is
! a square with `order - k + 1` nodes in each direction.
! Order 0 gives one point, the centroid of the reference pyramid.
!
! `xij` maps the points with the shape functions of the 5 node pyramid.
! The default is the biunit pyramid of [[RefElemDomain_Pyramid]].
!
! Changes:
!   - 2026-12-22: Implemented. It did not fill the coordinates before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/EquidistancePoint_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/EquidistancePoint_Pyramid_test_2.F90)
!
! See also: [[LagrangeDOF_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION EquidistancePoint_Pyramid(order, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates in $x_{iJ}$ format
    !! number of rows = nsd
    !! number of cols = 5
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! returned coordinates in $x_{iJ}$ format
  END FUNCTION EquidistancePoint_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Computes the equidistant nodal coordinates of a Pyramid.
!
! This routine works like [[EquidistancePoint_Pyramid]], but it does not
! allocate memory. You must pass a preallocated `ans`.
! It sets `nrow` to `SIZE(xij, 1)`, or 3 without `xij`, and `ncol` to
! `LagrangeDOF_Pyramid(order)`.
! `ans` needs at least `nrow` rows and `ncol` columns.
!
! Changes:
!   - 2026-12-22: Implemented. It only set `nrow` and `ncol` before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/EquidistancePoint_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/EquidistancePoint_Pyramid_test_2.F90)
!
! See also: [[EquidistancePoint_Pyramid]], [[LagrangeDOF_Pyramid]]

INTERFACE
  MODULE PURE SUBROUTINE EquidistancePoint_Pyramid_(order, ans, nrow, ncol, &
                                                    xij)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coordinates in $x_{iJ}$ format, one column per node
    !! needs at least 3 rows and `LagrangeDOF_Pyramid(order)` columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `ans` that the routine fills
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates in $x_{iJ}$ format
    !! number of rows = nsd
    !! number of cols = 5
  END SUBROUTINE EquidistancePoint_Pyramid_
END INTERFACE

!----------------------------------------------------------------------------
!                                            InterpolationPoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the interpolation points of a Pyramid.
!
! This function returns the coordinates of the interpolation points
! for the given `order` and point type `ipType`.
! The coordinates are in $x_{iJ}$ format, one column per point.
!
! The order of the points is that of [[EquidistancePoint_Pyramid]].
!
! The points on a face are those of the triangle or the quadrangle with the
! same vertices and the same `ipType`. So a Pyramid fits to a tetrahedron, a
! prism or a hexahedron. The points inside come from the points on the faces,
! layer by layer.
!
! The point types are
!
! 1. `Equidistance`;
! 2. `GaussLegendreLobatto` and `GaussChebyshevLobatto`;
! 3. `IsaacLegendre` and `IsaacChebyshev`, the same as the types in 2;
! 4. `BlythPozLegendre` and `BlythPozChebyshev`;
! 5. `GaussUltrasphericalLobatto`, which needs `lambda`;
! 6. `GaussJacobiLobatto`, which needs `alpha` and `beta`, both equal.
!
! For order 0 the only point is the centroid, for each `ipType`.
! Up to order 2 all types give the equidistant points.
! From about order 5, use a Lobatto type. The Lagrange functions of the
! equidistant points become large there.
!
! @note
! `layout` is not used; the layout is always VEFC.
! @endnote
!
! @warning
! Any other `ipType`, such as `GaussLegendre`, prints an error to `stderr`
! and gives a 0 by 0 array. Its points do not include the vertices.
! @endwarning
!
! Changes:
!   - 2026-12-23: Supports the Lobatto, Isaac and BlythPoz types.
!   - 2026-12-22: Another `ipType` gives an empty array instead of an
!     unallocated one, and prints an error.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/InterpolationPoint_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/InterpolationPoint_Pyramid_test_2.F90)
!   Lobatto, Isaac and BlythPoz types
!
! See also: [[InterpolationPoint_Pyramid_]], [[EquidistancePoint_Pyramid]]

INTERFACE
  MODULE FUNCTION InterpolationPoint_Pyramid(order, ipType, layout, &
                                   xij, alpha, beta, lambda) RESULT(nodecoord)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of interpolation points, such as `Equidistance`
    CHARACTER(*), INTENT(IN) :: layout
    !! layout of the points, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates in $x_{iJ}$ format
    !! number of rows = nsd
    !! number of cols = 5
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! parameters of the Jacobi and ultraspherical polynomials
    REAL(DFP), ALLOCATABLE :: nodecoord(:, :)
    !! interpolation points in $x_{iJ}$ format
  END FUNCTION InterpolationPoint_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                            InterpolationPoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the interpolation points of a Pyramid.
!
! This routine works like [[InterpolationPoint_Pyramid]], but it does
! not allocate memory. You must pass a preallocated `ans`.
!
! @warning
! An `ipType` without Pyramid points prints an error message to `stderr`.
! It sets `nrow` and `ncol` to 0 and does not change `ans`.
! @endwarning
!
! Changes:
!   - 2026-12-10: Sets `nrow` and `ncol` to 0
!   - 2026-12-22: Implemented for `Equidistance`.
!   - 2026-12-23: Supports the Lobatto, Isaac and BlythPoz types.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/InterpolationPoint_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/InterpolationPoint_Pyramid_test_2.F90)
!   Lobatto, Isaac and BlythPoz types
!
! See also: [[InterpolationPoint_Pyramid]]

INTERFACE
  MODULE SUBROUTINE InterpolationPoint_Pyramid_(order, ipType, ans, &
                                 nrow, ncol, layout, xij, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of interpolation points, such as `Equidistance`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `ans` that the routine fills
    CHARACTER(*), INTENT(IN) :: layout
    !! layout of the points
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates in $x_{iJ}$ format
    !! number of rows = nsd
    !! number of cols = 5
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! parameters of the Jacobi and ultraspherical polynomials
  END SUBROUTINE InterpolationPoint_Pyramid_
END INTERFACE

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of one Lagrange polynomial of a Pyramid.
!
! This function returns the coefficients of the `i`th Lagrange
! polynomial of the given `order`. The polynomial is 1 at the `i`th
! point of `xij` and 0 at the other points.
!
! The Lagrange functions of a Pyramid are not polynomials. The routine
! writes them in the basis of [[OrthogonalBasis_Pyramid]].
! `xij` must have [[LagrangeDOF_Pyramid]] columns. The points are in the
! biunit Pyramid.
!
! Use [[LagrangeCoeff_Pyramid2]] if you have the Vandermonde matrix of your
! own basis.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-22: Returns zeros and prints an error. It returned
!     undefined values before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeCoeff_Pyramid_test_1.F90)
!
! See also: [[LagrangeCoeff_Pyramid1_]]

INTERFACE LagrangeCoeff_Pyramid
  MODULE FUNCTION LagrangeCoeff_Pyramid1(order, i, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, from 1 to `SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    REAL(DFP) :: ans(SIZE(xij, 2))
    !! coefficients of the `i`th Lagrange polynomial
  END FUNCTION LagrangeCoeff_Pyramid1
END INTERFACE LagrangeCoeff_Pyramid

!----------------------------------------------------------------------------
!                                                   LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of one Lagrange polynomial of a Pyramid.
!
! This function returns the coefficients of the `i`th Lagrange
! polynomial. You pass the Vandermonde matrix `v` of the
! interpolation points. The polynomial is 1 at the `i`th point
! and 0 at the other points.
!
! The function factorizes a copy of `v`. It leaves `v` unchanged.
! Use [[LagrangeCoeff_Pyramid3]] if you already have the factors.
!
! @note
! `order` and `isVandermonde` are not used. `isVandermonde` only lets
! the compiler tell this function from the other specific functions.
! @endnote
!
! See also: [[LagrangeCoeff_Pyramid2_]]

INTERFACE LagrangeCoeff_Pyramid
  MODULE FUNCTION LagrangeCoeff_Pyramid2(order, i, v, isVandermonde) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, not used
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix, a square matrix
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! only selects this specific function, its value is not used
    REAL(DFP) :: ans(SIZE(v, 1))
    !! coefficients of the `i`th Lagrange polynomial
  END FUNCTION LagrangeCoeff_Pyramid2
END INTERFACE LagrangeCoeff_Pyramid

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of one Lagrange polynomial of a Pyramid.
!
! This function returns the coefficients of the `i`th Lagrange
! polynomial. You pass the LU factors of the Vandermonde matrix
! in `v` and the pivot indices in `ipiv`. The polynomial is 1 at the
! `i`th point and 0 at the other points.
!
! This saves work when you need many polynomials, because you
! factorize the matrix only once.
!
! @note
! `order` is not used.
! @endnote
!
! See also: [[LagrangeCoeff_Pyramid3_]]

INTERFACE LagrangeCoeff_Pyramid
  MODULE FUNCTION LagrangeCoeff_Pyramid3(order, i, v, ipiv) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, not used
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices from the LU factorization
    REAL(DFP) :: ans(SIZE(v, 1))
    !! coefficients of the `i`th Lagrange polynomial
  END FUNCTION LagrangeCoeff_Pyramid3
END INTERFACE LagrangeCoeff_Pyramid

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of all Lagrange polynomials of a Pyramid.
!
! This function returns the coefficients of all Lagrange polynomials
! of the given `order` as a square matrix.
! The matrix is the inverse of the Vandermonde matrix of `xij`.
!
! The Lagrange functions of a Pyramid are not polynomials. The routine
! writes them in the basis of [[OrthogonalBasis_Pyramid]].
! Column `j` of `ans` belongs to the `j`th function.
! `xij` must have [[LagrangeDOF_Pyramid]] columns.
!
! For a wrong `basisType` the routine prints an error message to `stderr`
! and returns zeros.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-22: Returns zeros and prints an error. It returned
!     undefined values before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeCoeff_Pyramid_test_1.F90)
!
! See also: [[LagrangeCoeff_Pyramid4_]]

INTERFACE LagrangeCoeff_Pyramid
  MODULE FUNCTION LagrangeCoeff_Pyramid4(order, xij, basisType, &
                                  refPyramid, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
    REAL(DFP) :: ans(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of all Lagrange polynomials
  END FUNCTION LagrangeCoeff_Pyramid4
END INTERFACE LagrangeCoeff_Pyramid

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the coefficients of one Lagrange polynomial of a Pyramid.
!
! This routine works like [[LagrangeCoeff_Pyramid1]], but it does not
! allocate memory. You must pass a preallocated `ans`.
!
! It sets `tsize` to `SIZE(xij, 2)`.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-22: Sets `tsize` to 0 and prints an error. It wrote
!     undefined values to `ans` before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeCoeff_Pyramid_test_1.F90)
!
! See also: [[LagrangeCoeff_Pyramid1]]

INTERFACE LagrangeCoeff_Pyramid_
  MODULE SUBROUTINE LagrangeCoeff_Pyramid1_(order, i, xij, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, from 1 to `SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients of the `i`th Lagrange polynomial
    !! needs at least `SIZE(xij, 2)` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written to `ans`
  END SUBROUTINE LagrangeCoeff_Pyramid1_
END INTERFACE LagrangeCoeff_Pyramid_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the coefficients of one Lagrange polynomial of a Pyramid.
!
! This routine works like [[LagrangeCoeff_Pyramid2]], but it does not
! allocate memory. You must pass a preallocated `ans`.
! It sets `tsize` to `SIZE(v, 1)` and writes the coefficients to
! `ans(1:tsize)`.
!
! @note
! `order` and `isVandermonde` are not used.
! @endnote
!
! See also: [[LagrangeCoeff_Pyramid2]]

INTERFACE LagrangeCoeff_Pyramid_
  MODULE SUBROUTINE LagrangeCoeff_Pyramid2_(order, i, v, isVandermonde, &
                                            ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, not used
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix, a square matrix
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! only selects this specific routine, its value is not used
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients of the `i`th Lagrange polynomial
    !! needs at least `SIZE(v, 1)` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written to `ans`
  END SUBROUTINE LagrangeCoeff_Pyramid2_
END INTERFACE LagrangeCoeff_Pyramid_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the coefficients of one Lagrange polynomial of a Pyramid.
!
! This routine works like [[LagrangeCoeff_Pyramid3]], but it does not
! allocate memory. You must pass a preallocated `ans`.
! It sets `tsize` to `SIZE(v, 1)` and writes the coefficients to
! `ans(1:tsize)`.
!
! @note
! `order` is not used.
! @endnote
!
! See also: [[LagrangeCoeff_Pyramid3]]

INTERFACE LagrangeCoeff_Pyramid_
  MODULE SUBROUTINE LagrangeCoeff_Pyramid3_(order, i, v, ipiv, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, not used
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices from the LU factorization
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients of the `i`th Lagrange polynomial
    !! needs at least `SIZE(v, 1)` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written to `ans`
  END SUBROUTINE LagrangeCoeff_Pyramid3_
END INTERFACE LagrangeCoeff_Pyramid_

!----------------------------------------------------------------------------
!                                                 LagrangeCoeff_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the coefficients of all Lagrange polynomials of a Pyramid.
!
! This routine works like [[LagrangeCoeff_Pyramid4]], but it does not
! allocate memory. You must pass a preallocated `ans`.
!
! It sets `nrow` and `ncol` to `SIZE(xij, 2)`.
!
! For a wrong `basisType` the routine prints an error message to `stderr`.
! It then sets `nrow` and `ncol` to 0 and does not change `ans`.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-22: Sets `nrow` and `ncol` to 0 and prints an error.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeCoeff_Pyramid_test_1.F90)
!
! See also: [[LagrangeCoeff_Pyramid4]]

INTERFACE LagrangeCoeff_Pyramid_
  MODULE SUBROUTINE LagrangeCoeff_Pyramid4_(order, xij, basisType, &
                             refPyramid, alpha, beta, lambda, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coefficients of all Lagrange polynomials
    !! needs at least `SIZE(xij, 2)` rows and columns
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `ans` that the routine fills
  END SUBROUTINE LagrangeCoeff_Pyramid4_
END INTERFACE LagrangeCoeff_Pyramid_

!----------------------------------------------------------------------------
!                                                    QuadratureNumber_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-23
! summary: Returns the number of quadrature points of a Pyramid.
!
! This function returns the number of points of the rule that
! [[QuadraturePoint_Pyramid3_]] builds for the same orders and types.
! For the rule of [[QuadraturePoint_Pyramid1]], pass the same order three
! times and the same type twice.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[QuadratureNumber_Line]]

INTERFACE
  MODULE FUNCTION QuadratureNumber_Pyramid(p, q, r, quadType1, quadType2) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q
    !! orders of the integrand in the x and y directions of the base
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2
    !! quadrature types in the x and y directions of the base, for example
    !! `GaussLegendre`
    INTEGER(I4B) :: ans
    !! number of quadrature points
  END FUNCTION QuadratureNumber_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns quadrature points of a Pyramid from an order.
!
! This function returns the quadrature points and weights of a Pyramid.
!
! The rule is exact for polynomials up to total degree `order`. It is also
! exact for the product of two functions of [[OrthogonalBasis_Pyramid]] of
! order `p` if `order` is at least `2 * p`. With `xij` this holds only if the
! base is a parallelogram.
!
! The rule is a product. In the two directions of the base it uses
! `quadType`. In z it always uses a Gauss-Jacobi rule for the weight
! $(1-z)^2$. This weight comes from the map of a cube to the Pyramid. No
! point lies on the apex.
!
! If `xij` is present, the rule is on the Pyramid with these vertices, and
! `refPyramid` is not used. The weights sum to the volume of the Pyramid.
!
! Rows 1 to 3 of `ans` hold the points. Row 4 holds the weights.
!
! Changes:
!   - 2026-12-23: Implemented.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[QuadraturePoint_Pyramid2]], [[QuadraturePoint_Pyramid1_]]

INTERFACE QuadraturePoint_Pyramid
  MODULE FUNCTION QuadraturePoint_Pyramid1(order, quadType, refPyramid, &
                                           xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type in the two directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! points and weights, 4 rows and one column per point
  END FUNCTION QuadraturePoint_Pyramid1
END INTERFACE QuadraturePoint_Pyramid

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns quadrature points of a Pyramid from a point count.
!
! This function returns the quadrature points and weights of a Pyramid.
! There are `nips(1)` points in each direction, so `nips(1)**3` in total.
!
! The rule is a product. In the two directions of the base it uses
! `quadType`. In z it always uses a Gauss-Jacobi rule for the weight
! $(1-z)^2$. This weight comes from the map of a cube to the Pyramid. No
! point lies on the apex.
!
! If `xij` is present, the rule is on the Pyramid with these vertices, and
! `refPyramid` is not used. The weights sum to the volume of the Pyramid.
!
! Rows 1 to 3 of `ans` hold the points. Row 4 holds the weights.
!
! Changes:
!   - 2026-12-23: Implemented.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[QuadraturePoint_Pyramid1]], [[QuadraturePoint_Pyramid2_]]

INTERFACE QuadraturePoint_Pyramid
  MODULE FUNCTION QuadraturePoint_Pyramid2(nips, quadType, refPyramid, xij) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of integration points in each direction
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type in the two directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! points and weights, 4 rows and one column per point
  END FUNCTION QuadraturePoint_Pyramid2
END INTERFACE QuadraturePoint_Pyramid

!----------------------------------------------------------------------------
!                                                    QuadraturePoint_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-23
! summary: Computes quadrature points of a Pyramid from an order.
!
! This routine works like [[QuadraturePoint_Pyramid1]], but it does not
! allocate memory. You must pass a preallocated `ans`.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[QuadraturePoint_Pyramid1]], [[QuadratureNumber_Pyramid]]

INTERFACE QuadraturePoint_Pyramid_
  MODULE SUBROUTINE QuadraturePoint_Pyramid1_(order, quadType, refPyramid, &
                                              xij, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type in the two directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points and weights
    !! needs at least 4 rows and one column per point
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is 4 and `ncol` is the number of points
  END SUBROUTINE QuadraturePoint_Pyramid1_
END INTERFACE QuadraturePoint_Pyramid_

!----------------------------------------------------------------------------
!                                                    QuadraturePoint_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-23
! summary: Computes quadrature points of a Pyramid from a point count.
!
! This routine works like [[QuadraturePoint_Pyramid2]], but it does not
! allocate memory. You must pass a preallocated `ans`.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[QuadraturePoint_Pyramid2]]

INTERFACE QuadraturePoint_Pyramid_
  MODULE SUBROUTINE QuadraturePoint_Pyramid2_(nips, quadType, refPyramid, &
                                              xij, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of integration points in each direction
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type in the two directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points and weights
    !! needs at least 4 rows and one column per point
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is 4 and `ncol` is the number of points
  END SUBROUTINE QuadraturePoint_Pyramid2_
END INTERFACE QuadraturePoint_Pyramid_

!----------------------------------------------------------------------------
!                                                    QuadraturePoint_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-23
! summary: Computes quadrature points of a Pyramid from three orders.
!
! This routine computes the quadrature points and weights of a Pyramid
! from the order in each direction of the cube that is mapped to the Pyramid:
!
!   $$ x = (1-z)a, \quad y = (1-z)b $$
!
! Here `p` is the order in $a$, `q` in $b$ and `r` in $z$. The monomial
! $x^i y^j z^k$ has order `i` in $a$, `j` in $b$ and `i + j + k` in $z$.
!
! The rule is a product. In the two directions of the base it uses
! `quadType1` and `quadType2`. In z it always uses a Gauss-Jacobi rule for
! the weight $(1-z)^2$. This weight comes from the map of a cube to the
! Pyramid. No point lies on the apex.
!
! If `xij` is present, the rule is on the Pyramid with these vertices, and
! `refPyramid` is not used. The weights sum to the volume of the Pyramid.
!
! Rows 1 to 3 of `ans` hold the points. Row 4 holds the weights.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[QuadraturePoint_Pyramid4_]], [[QuadratureNumber_Pyramid]]

INTERFACE QuadraturePoint_Pyramid_
  MODULE SUBROUTINE QuadraturePoint_Pyramid3_(p, q, r, quadType1, quadType2, &
               refPyramid, xij, alpha1, beta1, lambda1, alpha2, beta2, &
                                              lambda2, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: p, q
    !! orders of the integrand in the x and y directions of the base
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2
    !! quadrature types in the x and y directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points and weights
    !! needs at least 4 rows and one column per point
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is 4 and `ncol` is the number of points
  END SUBROUTINE QuadraturePoint_Pyramid3_
END INTERFACE QuadraturePoint_Pyramid_

!----------------------------------------------------------------------------
!                                                    QuadraturePoint_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-23
! summary: Computes quadrature points of a Pyramid from three counts.
!
! This routine computes the quadrature points and weights of a Pyramid
! from the number of points in each direction. The total number of points is
! `nipsx(1) * nipsy(1) * nipsz(1)`. The index in x runs first, then the
! index in y, then the index in z.
!
! The rule is a product. In the two directions of the base it uses
! `quadType1` and `quadType2`. In z it always uses a Gauss-Jacobi rule for
! the weight $(1-z)^2$. This weight comes from the map of a cube to the
! Pyramid. No point lies on the apex.
!
! If `xij` is present, the rule is on the Pyramid with these vertices, and
! `refPyramid` is not used. The weights sum to the volume of the Pyramid.
!
! Rows 1 to 3 of `ans` hold the points. Row 4 holds the weights.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[QuadraturePoint_Pyramid3_]]

INTERFACE QuadraturePoint_Pyramid_
  MODULE SUBROUTINE QuadraturePoint_Pyramid4_(nipsx, nipsy, nipsz, &
    quadType1, quadType2, refPyramid, xij, alpha1, beta1, lambda1, alpha2, &
    beta2, lambda2, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of integration points in the x direction of the base
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of integration points in the y direction of the base
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of integration points in the z direction
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2
    !! quadrature types in the x and y directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and ultraspherical parameters in the y direction
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points and weights
    !! needs at least 4 rows and one column per point
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written to `ans`
    !! `nrow` is 4 and `ncol` is the number of points
  END SUBROUTINE QuadraturePoint_Pyramid4_
END INTERFACE QuadraturePoint_Pyramid_

!----------------------------------------------------------------------------
!                                               TensorQuadraturePoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns tensor-product quadrature points of a Pyramid.
!
! This function returns the same rule as [[QuadraturePoint_Pyramid1]],
! which is already a tensor product.
!
! Changes:
!   - 2026-12-23: Implemented.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[TensorQuadraturePoint_Pyramid2]]

INTERFACE TensorQuadraturePoint_Pyramid
  MODULE FUNCTION TensorQuadraturePoint_Pyramid1(order, quadType, &
                                           refPyramid, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type in the two directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! points and weights, 4 rows and one column per point
  END FUNCTION TensorQuadraturePoint_Pyramid1
END INTERFACE TensorQuadraturePoint_Pyramid

!----------------------------------------------------------------------------
!                                               TensorQuadraturePoint_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns tensor-product quadrature points of a Pyramid.
!
! This function returns the quadrature points and weights of a Pyramid for
! the given numbers of points `nipsx`, `nipsy` and `nipsz`.
! See [[QuadraturePoint_Pyramid4_]] for the rule and the order of the points.
!
! Changes:
!   - 2026-12-23: Implemented.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/QuadraturePoint_Pyramid_test_1.F90)
!
! See also: [[TensorQuadraturePoint_Pyramid1]]

INTERFACE TensorQuadraturePoint_Pyramid
  MODULE FUNCTION TensorQuadraturePoint_Pyramid2(nipsx, nipsy, nipsz, &
                                 quadType, refPyramid, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of integration points in the x direction of the base
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of integration points in the y direction of the base
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of integration points in the z direction
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature type in the two directions of the base, for example
    !! `GaussLegendre`
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; not used if `xij` is present
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertices of the Pyramid, 3 rows and one column per vertex
    !! the apex is column 5
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! points and weights, 4 rows and one column per point
  END FUNCTION TensorQuadraturePoint_Pyramid2
END INTERFACE TensorQuadraturePoint_Pyramid

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns all Lagrange polynomials of a Pyramid at one point.
!
! This function evaluates all Lagrange polynomials of the given `order`
! at the point `x`.
! The result `ans` has `SIZE(xij, 2)` entries.
!
! The Lagrange functions of a Pyramid are not polynomials. The routine
! writes them in the basis of [[OrthogonalBasis_Pyramid]].
!
! The routine computes the coefficients in every call. To avoid this, pass
! `coeff`. The first call fills it. Later calls with `firstCall=.FALSE.`
! use it. Keep `order`, `xij` and `refPyramid` the same in these calls.
!
! For a wrong `basisType` the routine prints an error message to `stderr`
! and returns zeros.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-10: Prints an error message and returns zeros
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeEvalAll_Pyramid_test_1.F90)
!
! See also: [[LagrangeEvalAll_Pyramid_]]

INTERFACE LagrangeEvalAll_Pyramid
  MODULE FUNCTION LagrangeEvalAll_Pyramid1( &
    & order, &
    & x, &
    & xij, &
    & refPyramid, &
    & coeff, &
    & firstCall, &
    & basisType, &
    & alpha, &
    & beta, &
    & lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(3)
    !! evaluation point
    !! `x(1)` is the x coordinate
    !! `x(2)` is the y coordinate
    !! `x(3)` is the z coordinate
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    !! 3 rows, one column per degree of freedom
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! if true, the routine computes `coeff`
    !! if false, the routine uses the `coeff` you pass
    !! default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
    REAL(DFP) :: ans(SIZE(xij, 2))
    !! values of the Lagrange polynomials at the point `x`
  END FUNCTION LagrangeEvalAll_Pyramid1
END INTERFACE LagrangeEvalAll_Pyramid

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Computes all Lagrange polynomials of a Pyramid at one point.
!
! This routine works like [[LagrangeEvalAll_Pyramid]] for one point, but
! it does not allocate memory. You must pass a preallocated `ans`.
!
! It sets `tsize` to `SIZE(xij, 2)`.
!
! For a wrong `basisType` the routine prints an error message to `stderr`.
! It then sets `tsize` to 0 and does not change `ans`.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-10: Sets `tsize` to 0
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeEvalAll_Pyramid_test_1.F90)
!
! See also: [[LagrangeEvalAll_Pyramid]]

INTERFACE LagrangeEvalAll_Pyramid_
  MODULE SUBROUTINE LagrangeEvalAll_Pyramid1_(order, x, xij, ans, tsize, &
                 refPyramid, coeff, firstCall, basisType, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(3)
    !! evaluation point
    !! `x(1)` is the x coordinate
    !! `x(2)` is the y coordinate
    !! `x(3)` is the z coordinate
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    !! 3 rows, one column per degree of freedom
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! values of the Lagrange polynomials at the point `x`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries of `ans` that the routine fills
    !! `tsize = SIZE(xij, 2)`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! if true, the routine computes `coeff`
    !! if false, the routine uses the `coeff` you pass
    !! default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
  END SUBROUTINE LagrangeEvalAll_Pyramid1_
END INTERFACE LagrangeEvalAll_Pyramid_

!----------------------------------------------------------------------------
!                                                LagrangeEvalAll_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns all Lagrange polynomials of a Pyramid at many points.
!
! This function evaluates all Lagrange polynomials of the given `order`
! at the points `x`.
! The result `ans` has shape `(SIZE(x, 2), SIZE(xij, 2))`.
!
! The Lagrange functions of a Pyramid are not polynomials. The routine
! writes them in the basis of [[OrthogonalBasis_Pyramid]].
!
! The routine computes the coefficients in every call. To avoid this, pass
! `coeff`. The first call fills it. Later calls with `firstCall=.FALSE.`
! use it. Keep `order`, `xij` and `refPyramid` the same in these calls.
!
! For a wrong `basisType` the routine prints an error message to `stderr`
! and returns zeros.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-10: Returns zeros
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeEvalAll_Pyramid_test_1.F90)
!
! See also: [[LagrangeEvalAll_Pyramid_]]

INTERFACE LagrangeEvalAll_Pyramid
  MODULE FUNCTION LagrangeEvalAll_Pyramid2( &
    & order, &
    & x, &
    & xij, &
    & refPyramid, &
    & coeff, &
    & firstCall, &
    & basisType, &
    & alpha, &
    & beta, &
    & lambda &
    & ) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! evaluation points, one column per point
    !! `x(1, :)` holds the x coordinates
    !! `x(2, :)` holds the y coordinates
    !! `x(3, :)` holds the z coordinates
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! if true, the routine computes `coeff`
    !! if false, the routine uses the `coeff` you pass
    !! default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2))
    !! values of the Lagrange polynomials at the points `x`
    !! row: evaluation point, column: Lagrange polynomial
  END FUNCTION LagrangeEvalAll_Pyramid2
END INTERFACE LagrangeEvalAll_Pyramid

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Computes all Lagrange polynomials of a Pyramid at many points.
!
! This routine works like [[LagrangeEvalAll_Pyramid]] for many points, but
! it does not allocate memory. You must pass a preallocated `ans`.
!
! It sets `nrow` to `SIZE(x, 2)` and `ncol` to `SIZE(xij, 2)`.
!
! For a wrong `basisType` the routine prints an error message to `stderr`.
! It then sets `nrow` and `ncol` to 0 and does not change `ans`.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-10: Sets `nrow` and `ncol` to 0
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeEvalAll_Pyramid_test_1.F90)
!
! See also: [[LagrangeEvalAll_Pyramid]]

INTERFACE LagrangeEvalAll_Pyramid_
  MODULE SUBROUTINE LagrangeEvalAll_Pyramid2_(order, x, xij, ans, nrow, &
           ncol, refPyramid, coeff, firstCall, basisType, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! evaluation points, one column per point
    !! `x(1, :)` holds the x coordinates
    !! `x(2, :)` holds the y coordinates
    !! `x(3, :)` holds the z coordinates
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! values of the Lagrange polynomials at the points `x`
    !! row: evaluation point, column: Lagrange polynomial
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! extent of `ans` that the routine fills
    !! `nrow = SIZE(x, 2)`, `ncol = SIZE(xij, 2)`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! if true, the routine computes `coeff`
    !! if false, the routine uses the `coeff` you pass
    !! default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
  END SUBROUTINE LagrangeEvalAll_Pyramid2_
END INTERFACE LagrangeEvalAll_Pyramid_

!----------------------------------------------------------------------------
!                                       LagrangeGradientEvalAll_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns the gradients of all Lagrange polynomials of a Pyramid.
!
! This function returns the gradients of all Lagrange polynomials of the
! given `order` at the points `x`.
! The result `ans` has shape `(SIZE(x, 2), SIZE(xij, 2), 3)`.
!
! The Lagrange functions of a Pyramid are not polynomials. The routine
! writes them in the basis of [[OrthogonalBasis_Pyramid]].
! At the apex the gradient of most functions depends on the direction. There
! the routine returns the value on the axis of the Pyramid.
!
! The routine computes the coefficients in every call. To avoid this, pass
! `coeff`. The first call fills it. Later calls with `firstCall=.FALSE.`
! use it. Keep `order`, `xij` and `refPyramid` the same in these calls.
!
! For a wrong `basisType` the routine prints an error message to `stderr`
! and returns zeros.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-10: Returns zeros
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeGradientEvalAll_Pyramid_test_1.F90)
!
! See also: [[LagrangeGradientEvalAll_Pyramid_]]

INTERFACE LagrangeGradientEvalAll_Pyramid
  MODULE FUNCTION LagrangeGradientEvalAll_Pyramid1( &
    & order, &
    & x, &
    & xij, &
    & refPyramid, &
    & coeff, &
    & firstCall, &
    & basisType, &
    & alpha, &
    & beta, &
    & lambda &
    & ) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! evaluation points, one column per point
    !! `x(1, :)` holds the x coordinates
    !! `x(2, :)` holds the y coordinates
    !! `x(3, :)` holds the z coordinates
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! if true, the routine computes `coeff`
    !! if false, the routine uses the `coeff` you pass
    !! default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2), 3)
    !! gradients of the Lagrange polynomials at the points `x`.
    !! The first index is the evaluation point.
    !! The second index is the Lagrange polynomial.
    !! The third index is the spatial direction.
  END FUNCTION LagrangeGradientEvalAll_Pyramid1
END INTERFACE LagrangeGradientEvalAll_Pyramid

!----------------------------------------------------------------------------
!                                      LagrangeGradientEvalAll_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Computes the gradients of all Lagrange polynomials of a Pyramid.
!
! This routine works like [[LagrangeGradientEvalAll_Pyramid]], but it does
! not allocate memory. You must pass a preallocated `ans`.
!
! It sets `dim1` to `SIZE(x, 2)`, `dim2` to `SIZE(xij, 2)` and
! `dim3` to 3.
!
! For a wrong `basisType` the routine prints an error message to `stderr`.
! It then sets `dim1`, `dim2` and `dim3` to 0 and does not change `ans`.
!
! Changes:
!   - 2026-12-23: Implemented.
!   - 2026-12-10: Sets `dim1`, `dim2` and `dim3` to 0
!
! Examples
!
! - [test 1](|base|Pyramid/examples/LagrangeGradientEvalAll_Pyramid_test_1.F90)
!
! See also: [[LagrangeGradientEvalAll_Pyramid]]

INTERFACE LagrangeGradientEvalAll_Pyramid_
  MODULE SUBROUTINE LagrangeGradientEvalAll_Pyramid1_(order, x, xij, ans, &
           dim1, dim2, dim3, refPyramid, coeff, firstCall, basisType, alpha, &
                                                      beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! evaluation points, one column per point
    !! `x(1, :)` holds the x coordinates
    !! `x(2, :)` holds the y coordinates
    !! `x(3, :)` holds the z coordinates
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradients of the Lagrange polynomials at the points `x`.
    !! The first index is the evaluation point.
    !! The second index is the Lagrange polynomial.
    !! The third index is the spatial direction.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extent of `ans` that the routine fills
    !! `dim1 = SIZE(x, 2)`, `dim2 = SIZE(xij, 2)`, `dim3 = 3`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPyramid
    !! reference Pyramid, "UNIT" or "BIUNIT"; default "BIUNIT"
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! if true, the routine computes `coeff`
    !! if false, the routine uses the `coeff` you pass
    !! default is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! `Orthogonal` or `Monomial`, both use the orthogonal basis
    !! any other value is an error
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical polynomial parameter, not used
  END SUBROUTINE LagrangeGradientEvalAll_Pyramid1_
END INTERFACE LagrangeGradientEvalAll_Pyramid_

!----------------------------------------------------------------------------
!                                                     OrthogonalBasis_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Returns the orthogonal basis of a Pyramid.
!
! Evaluates the orthogonal basis of the given `order` at the points `xij`.
! The basis has `LagrangeDOF_Pyramid(order)` functions.
!
! The functions are rational, not polynomial. They span the space that a
! conforming Pyramid needs. The space holds all polynomials of degree
! `order`. On a triangular face it gives the polynomials of a triangle, and
! on the base those of a quadrangle.
!
! Formula, on the biunit Pyramid, with $m = \max(i, j)$:
!
!   $$ \phi_{ijk} = P_i\left(\frac{x}{1-z}\right)
!   P_j\left(\frac{y}{1-z}\right) (1-z)^m P_k^{(2m+2, 0)}(2z-1) $$
!
! Here `P_i` is a Legendre polynomial and `P_k^{(2m+2, 0)}` is a Jacobi
! polynomial. The indices are `i, j = 0, ..., order` and
! `k = 0, ..., order - m`. The index `k` runs first, then `j`, then `i`.
! The first function is the constant 1.
!
! The functions are orthogonal but not normalized:
!
!   $$ \int \phi_{ijk}^2 = \frac{4}{(2i+1)(2j+1)(2k+2m+3)} $$
!
! For the unit Pyramid, the routine maps the points to the biunit Pyramid.
! The integral is then one quarter of the value above.
!
! @note
! The functions are continuous at the apex. There the value is that of the
! formula on the axis of the Pyramid.
! @endnote
!
! Examples
!
! - [test 1](|base|Pyramid/examples/OrthogonalBasis_Pyramid_test_1.F90)
!
! See also: [[OrthogonalBasis_Pyramid_]],
! [[OrthogonalBasisGradient_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION OrthogonalBasis_Pyramid(order, xij, refPyramid) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the basis, `order >= 0`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points in the reference Pyramid, one column per point
    !! `SIZE(xij, 1) = 3` and `SIZE(xij, 2)` is the number of points
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, `"UNIT"` or `"BIUNIT"`
    !! only the first letter counts, in either case
    REAL(DFP) :: ans(SIZE(xij, 2), &
                     (order + 1) * (order + 2) * (2 * order + 3) / 6)
    !! basis values
    !! `ans(i, j)` is function `j` at point `i`
  END FUNCTION OrthogonalBasis_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                    OrthogonalBasis_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Computes the orthogonal basis of a Pyramid.
!
! This routine works like [[OrthogonalBasis_Pyramid]], but it does not
! allocate memory. You must pass a preallocated `ans`.
! The routine writes `ans(1:nrow, 1:ncol)` and leaves the rest unchanged.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/OrthogonalBasis_Pyramid_test_1.F90)
!
! See also: [[OrthogonalBasis_Pyramid]]

INTERFACE
  MODULE PURE SUBROUTINE OrthogonalBasis_Pyramid_(order, xij, refPyramid, &
                                                  ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the basis, `order >= 0`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points in the reference Pyramid, one column per point
    !! `SIZE(xij, 1) = 3` and `SIZE(xij, 2)` is the number of points
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, `"UNIT"` or `"BIUNIT"`
    !! only the first letter counts, in either case
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! basis values
    !! `ans(i, j)` is function `j` at point `i`
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    !! `nrow = SIZE(xij, 2)`, `ncol = LagrangeDOF_Pyramid(order)`
  END SUBROUTINE OrthogonalBasis_Pyramid_
END INTERFACE

!----------------------------------------------------------------------------
!                                             OrthogonalBasisGradient_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Returns the gradient of the orthogonal basis of a Pyramid.
!
! Evaluates the gradient of the functions of [[OrthogonalBasis_Pyramid]] at
! the points `xij`. The functions have the same order.
!
! The derivatives are with respect to the coordinates of `refPyramid`.
!
! @warning
! The gradient of some functions has no single value at the apex. An
! example is `x * y / (1 - z)`. Its gradient depends on the direction from
! which you approach the apex.
! At the apex the routine returns the value on the axis of the Pyramid.
! Gauss points do not lie on the apex.
! @endwarning
!
! Examples
!
! - [test 1](|base|Pyramid/examples/OrthogonalBasisGradient_Pyramid_test_1.F90)
!
! See also: [[OrthogonalBasisGradient_Pyramid_]],
! [[OrthogonalBasis_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION OrthogonalBasisGradient_Pyramid(order, xij, &
                                                    refPyramid) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the basis, `order >= 0`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points in the reference Pyramid, one column per point
    !! `SIZE(xij, 1) = 3` and `SIZE(xij, 2)` is the number of points
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, `"UNIT"` or `"BIUNIT"`
    !! only the first letter counts, in either case
    REAL(DFP) :: ans(SIZE(xij, 2), &
                     (order + 1) * (order + 2) * (2 * order + 3) / 6, 3)
    !! gradient of the basis functions
    !! `ans(i, j, k)` is the derivative of function `j` with respect to
    !! coordinate `k` at point `i`
  END FUNCTION OrthogonalBasisGradient_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                            OrthogonalBasisGradient_Pyramid_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-23
! summary: Computes the gradient of the orthogonal basis of a Pyramid.
!
! This routine works like [[OrthogonalBasisGradient_Pyramid]], but it does
! not allocate memory. You must pass a preallocated `ans`.
! The routine writes `ans(1:dim1, 1:dim2, 1:dim3)` and leaves the rest
! unchanged.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/OrthogonalBasisGradient_Pyramid_test_1.F90)
!
! See also: [[OrthogonalBasisGradient_Pyramid]]

INTERFACE
  MODULE PURE SUBROUTINE OrthogonalBasisGradient_Pyramid_(order, xij, &
                                           refPyramid, ans, dim1, dim2, dim3)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the basis, `order >= 0`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points in the reference Pyramid, one column per point
    !! `SIZE(xij, 1) = 3` and `SIZE(xij, 2)` is the number of points
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! reference Pyramid, `"UNIT"` or `"BIUNIT"`
    !! only the first letter counts, in either case
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradient of the basis functions
    !! `ans(i, j, k)` is the derivative of function `j` with respect to
    !! coordinate `k` at point `i`
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! extent of `ans` that the routine writes
    !! `dim1 = SIZE(xij, 2)`, `dim2 = LagrangeDOF_Pyramid(order)`,
    !! `dim3 = 3`
  END SUBROUTINE OrthogonalBasisGradient_Pyramid_
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PyramidInterpolationUtility
