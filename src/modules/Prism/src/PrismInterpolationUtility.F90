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

MODULE PrismInterpolationUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String

IMPLICIT NONE

PRIVATE

PUBLIC :: LagrangeDegree_Prism
PUBLIC :: LagrangeDOF_Prism
PUBLIC :: LagrangeInDOF_Prism
PUBLIC :: EquidistanceInPoint_Prism

PUBLIC :: EquidistancePoint_Prism
PUBLIC :: EquidistancePoint_Prism_

PUBLIC :: InterpolationPoint_Prism
PUBLIC :: InterpolationPoint_Prism_
PUBLIC :: LagrangeCoeff_Prism
PUBLIC :: LagrangeCoeff_Prism_
PUBLIC :: QuadratureNumber_Prism
PUBLIC :: QuadraturePoint_Prism
PUBLIC :: QuadraturePoint_Prism_
PUBLIC :: TensorQuadraturePoint_Prism
PUBLIC :: RefElemDomain_Prism
PUBLIC :: LagrangeEvalAll_Prism
PUBLIC :: LagrangeEvalAll_Prism_
PUBLIC :: LagrangeGradientEvalAll_Prism
PUBLIC :: LagrangeGradientEvalAll_Prism_

PUBLIC :: EdgeConnectivity_Prism
PUBLIC :: FacetConnectivity_Prism
PUBLIC :: GetTotalDOF_Prism
PUBLIC :: GetTotalInDOF_Prism

INTEGER(I4B), PARAMETER :: CONST_tNODES = 6
INTEGER(I4B), PARAMETER :: CONST_tFACES = 5
INTEGER(I4B), PARAMETER :: CONST_tEDGES = 9
INTEGER(I4B), PARAMETER :: CONST_XIDIM = 3
INTEGER(I4B), PARAMETER :: CONST_MAX_NODES_FACE = 4
INTEGER(I4B), PARAMETER :: CONST_MIN_NODES_FACE = 3

!----------------------------------------------------------------------------
!                                                      GetTotalDOF_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of degrees of freedom (DOF) of a Lagrange
! polynomial on a prism.
!
! This function returns the total number of DOF of the element.
! This includes the DOF on vertices, edges, faces and in the cell.
!
! @note
! `baseContinuity` and `baseInterpolation` are not used.
! The result depends on `order` only.
! @endnote
!
! Formula:
!   $$ ans = \frac{(order+1)^2 (order+2)}{2} $$
!
! Examples
!
! - [test 1](|base|Prism/examples/GetTotalDOF_Prism_test_1.F90)
!
! See also: [[LagrangeDOF_Prism]], [[GetTotalInDOF_Prism]]

INTERFACE
  MODULE PURE FUNCTION GetTotalDOF_Prism(order, baseContinuity, &
                                         baseInterpolation) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis function family, not used
    INTEGER(I4B) :: ans
    !! total number of DOF
  END FUNCTION GetTotalDOF_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                       GetTotalInDOF_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of DOF of a Lagrange polynomial that lie
! strictly inside a prism.
!
! These DOF belong to the cell.
! They do not lie on a vertex, an edge or a face.
!
! @note
! `baseContinuity` and `baseInterpolation` are not used.
! The result depends on `order` only.
! @endnote
!
! For `order` less than 3 the result is 0.
!
! Changes:
!   - 2026-12-10: Returns 0 for order 0. It returned -1 before.
!
! Formula:
!   $$ ans = \frac{(order-1)^2 (order-2)}{2}, \quad order \ge 1 $$
!
! Examples
!
! - [test 1](|base|Prism/examples/GetTotalInDOF_Prism_test_1.F90)
! - [test 2](|base|Prism/examples/GetTotalInDOF_Prism_test_2.F90)
!   with order 0
!
! See also: [[LagrangeInDOF_Prism]], [[GetTotalDOF_Prism]]

INTERFACE
  MODULE PURE FUNCTION GetTotalInDOF_Prism(order, baseContinuity, &
                                           baseInterpolation) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis function family, not used
    INTEGER(I4B) :: ans
    !! number of DOF inside the cell
  END FUNCTION GetTotalInDOF_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                               EdgeConnectivity_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-07
! summary: Returns the vertex numbers of the 9 edges of a prism.
!
! Column `j` of the result holds the two local vertex numbers of edge `j`.
!
! @note
! `baseInterpol` and `baseContinuity` are not used.
! The result is the same for every basis family.
! @endnote
!
! Examples
!
! - [test 1](|base|Prism/examples/EdgeConnectivity_Prism_test_1.F90)
!
! See also: [[GetEdgeConnectivity_Prism]]

INTERFACE
  MODULE PURE FUNCTION EdgeConnectivity_Prism( &
    & baseInterpol,  &
    & baseContinuity) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! basis function family, not used
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, not used
    INTEGER(I4B) :: ans(2, CONST_tEDGES)
    !! edge connectivity, `ans(:, j)` holds the vertices of edge `j`
  END FUNCTION EdgeConnectivity_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                               FacetConnectivity_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-10
! summary: Returns the facet connectivity of the 5 faces of a prism.
!
! Column `j` of the result describes face `j`.
! Faces 1 and 5 are triangles.
! Faces 2, 3 and 4 are quadrangles.
! For a triangle, the unused last entry of the column is 0.
!
! @note
! `baseInterpol` and `baseContinuity` are not used.
! The result is the same for every basis family.
! @endnote
!
! Examples
!
! - [test 1](|base|Prism/examples/FacetConnectivity_Prism_test_1.F90)
!
! See also: [[GetFaceConnectivity_Prism]]

INTERFACE
  MODULE PURE FUNCTION FacetConnectivity_Prism( &
    & baseInterpol, &
    & baseContinuity) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! basis function family, not used
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, not used
    INTEGER(I4B) :: ans(2 + CONST_MAX_NODES_FACE, CONST_tFACES)
    !! `ans(1, iface)` is the number of nodes of facet `iface`.
    !! `ans(2, iface)` is the integer name of the facet element.
    !! `ans(3:2+ans(1, iface), iface)` are the node numbers.
  END FUNCTION FacetConnectivity_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                       RefElemDomain_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-03
! summary: Returns the reference element domain of a prism as a string.
!
! The result is `"UNIT"` or `"BIUNIT"`:
!
! - Lagrange, Serendipity and Hermit bases give `"UNIT"`.
! - Hierarchical and orthogonal bases give `"BIUNIT"`.
!
! The unit prism is the triangle (0,0), (1,0), (0,1) times $[0, 1]$.
! The biunit prism is the triangle (-1,-1), (1,-1), (-1,1) times
! $[-1, 1]$.
!
! @note
! The continuity must be `"H1"`. Only the first four letters of
! `baseInterpol` are read, and the case does not matter. The recognised
! prefixes are `LAGR`, `SERE`, `HERM`, `HIER`, `HEIR` and `ORTH`.
! Other names print an error to `stderr` and give an empty string.
! @endnote
!
! Changes:
!   - 2026-12-14: Implemented. It always returned an empty string before.
!
! Examples
!
! - [test 1](|base|Prism/examples/RefElemDomain_Prism_test_1.F90)

INTERFACE
  MODULE FUNCTION RefElemDomain_Prism(baseContinuity, baseInterpol) &
    & RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Continuity (conformity) of basis functions
    !! "H1", "HDiv", "HCurl", "DG"
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! Basis function family for Interpolation
    !! Lagrange, Hierarchy, Serendipity, Hermit, Orthogonal
    TYPE(String) :: ans
    !! `"UNIT"`, `"BIUNIT"` or an empty string
  END FUNCTION RefElemDomain_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                     LagrangeDegree_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the degrees of the monomials of a Lagrange polynomial
! on a prism.
!
! Returns the exponents of the monomials $x^a y^b z^c$.
! They satisfy $a + b \le$ `order` and $c \le$ `order`.
! Row `m` of `ans` holds `a`, `b` and `c` of monomial `m`.
! The exponent `a` changes fastest, then `b`, then `c`.
!
! Changes:
!   - 2026-12-10: Implemented. It left `ans` unallocated before.
!
! Returns:
!   ans : INTEGER(I4B)(:, :) - exponents, one row per monomial
!
! Formula:
!   $$ SIZE(ans, 1) = \frac{(order+1)^2 (order+2)}{2} $$
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeDegree_Prism_test_1.F90)
!
! See also: [[LagrangeDOF_Prism]]

INTERFACE
  MODULE PURE FUNCTION LagrangeDegree_Prism(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! exponents, `LagrangeDOF_Prism(order)` rows and 3 columns
  END FUNCTION LagrangeDegree_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                        LagrangeDOF_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of DOF of a Lagrange polynomial on a prism.
!
! This function returns the total number of DOF of the element.
! This includes the DOF on vertices, edges, faces and in the cell.
!
! Formula:
!   $$ ans = \frac{(order+1)^2 (order+2)}{2} $$
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeDOF_Prism_test_1.F90)
!
! See also: [[GetTotalDOF_Prism]], [[LagrangeInDOF_Prism]]

INTERFACE
  MODULE PURE FUNCTION LagrangeDOF_Prism(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B) :: ans
    !! total number of DOF
  END FUNCTION LagrangeDOF_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                     LagrangeInDOF_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of DOF of a Lagrange polynomial that lie
! strictly inside a prism.
!
! These DOF belong to the cell.
! They do not lie on a vertex, an edge or a face.
!
! For `order` less than 3 the result is 0.
!
! Changes:
!   - 2026-12-10: Returns 0 for order 0. It returned -1 before.
!
! Formula:
!   $$ ans = \frac{(order-1)^2 (order-2)}{2}, \quad order \ge 1 $$
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeInDOF_Prism_test_1.F90)
! - [test 2](|base|Prism/examples/LagrangeInDOF_Prism_test_2.F90)
!   with order 0
!
! See also: [[GetTotalInDOF_Prism]], [[LagrangeDOF_Prism]]

INTERFACE
  MODULE PURE FUNCTION LagrangeInDOF_Prism(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B) :: ans
    !! number of DOF inside the cell
  END FUNCTION LagrangeInDOF_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                           EquidistanceInPoint_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the equidistant points that lie strictly inside a
! prism.
!
! The points are the last `LagrangeInDOF_Prism(order)` columns of
! [[EquidistancePoint_Prism]]. For `order` less than 3 there is no such
! point and `ans` has no columns.
!
! Changes:
!   - 2026-12-14: Implemented. It always returned no points before.
!
! Examples
!
! - [test 1](|base|Prism/examples/EquidistanceInPoint_Prism_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION EquidistanceInPoint_Prism(order, xij) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the element
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the 6 vertices in $x_{iJ}$ format
    !! default is the unit prism
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! points inside the cell in $x_{iJ}$ format
  END FUNCTION EquidistanceInPoint_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Returns the equidistant nodal coordinates of a higher order
! prism element.
!
! Use the coordinates to build Lagrange polynomials.
! The result has $x_{iJ}$ format, one column per point.
! The points are listed in the VEFC layout:
!
! 1. the 6 vertices,
! 2. the nodes inside the 9 edges, in the order of
!    [[GetEdgeConnectivity_Prism]]; each edge runs from its lower to its
!    higher vertex,
! 3. the nodes inside the faces, in the face order 1, 5, 3, 4, 2: first
!    the two triangles, then the three quadrangles. Each face lists its
!    nodes in the VEFC layout of a triangle or a quadrangle whose
!    vertices are the face vertices of [[GetFaceConnectivity_Prism]],
! 4. the nodes inside the cell, layer by layer from the bottom; each
!    layer follows the order of the triangle points.
!
! Up to order 2 this is the Gmsh numbering (`Prism6`, `Prism18`).
!
! The points are built on the unit prism and mapped to `xij` with the
! linear shape functions of the prism.
!
! Changes:
!   - 2026-12-14: Implemented. It did not fill the coordinates before.
!
! Examples
!
! - [test 1](|base|Prism/examples/EquidistancePoint_Prism_test_1.F90)
!
! See also: [[EquidistancePoint_Prism_]], [[InterpolationPoint_Prism]]

INTERFACE
  MODULE PURE FUNCTION EquidistancePoint_Prism(order, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the element
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the 6 vertices in $x_{iJ}$ format
    !! default is the unit prism
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! points in $x_{iJ}$ format, `LagrangeDOF_Prism(order)` columns
  END FUNCTION EquidistancePoint_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Prism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Fills a preallocated array with equidistant nodal coordinates
! of a higher order prism element.
!
! The points and their order are those of [[EquidistancePoint_Prism]].
! The routine sets `nrow` to `SIZE(xij, 1)` (3 without `xij`) and `ncol`
! to `LagrangeDOF_Prism(order)`.
! The routine does not allocate memory.
!
! Changes:
!   - 2026-12-14: Implemented. It did not write the coordinates before.
!
! Examples
!
! - [test 1](|base|Prism/examples/EquidistancePoint_Prism_test_1.F90)
!
! See also: [[EquidistancePoint_Prism]]

INTERFACE
  MODULE PURE SUBROUTINE EquidistancePoint_Prism_(order, ans, nrow, ncol, &
                                                  xij)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the element
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! equidistant points in $x_{iJ}$ format
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `ans` that hold points
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the 6 vertices in $x_{iJ}$ format
    !! default is the unit prism
  END SUBROUTINE EquidistancePoint_Prism_
END INTERFACE

!----------------------------------------------------------------------------
!                                            InterpolationPoint_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the interpolation points on a prism.
!
! The points are products of the triangle points of `ipType` in the
! `(x, y)` plane and the line points of `ipType` along `z`.
! They are listed in the layout of [[EquidistancePoint_Prism]].
!
! - The triangle-only types `IsaacLegendre` and `BlythPozLegendre` use
!   Gauss-Legendre-Lobatto points along `z`. `IsaacChebyshev` and
!   `BlythPozChebyshev` use Gauss-Chebyshev-Lobatto points.
! - `Center`, and `order` 0, give one point, the centroid.
! - Types without triangle points (`Feket`, `Hesthaven`, `ChenBabuska`)
!   print an error to `stderr` and give no columns.
!
! @note
! Gauss types without end points (for example `GaussLegendre`) place no
! point on the boundary. The vertex, edge and face positions in the
! layout then refer to the outermost points of the grid.
! @endnote
!
! Changes:
!   - 2026-12-14: Supports every point type of the triangle. It supported
!     only `Equidistance` before.
!
! Examples
!
! - [test 1](|base|Prism/examples/InterpolationPoint_Prism_test_1.F90)
!
! See also: [[InterpolationPoint_Prism_]]

INTERFACE
  MODULE FUNCTION InterpolationPoint_Prism(order, ipType, layout, &
                                   xij, alpha, beta, lambda) RESULT(nodecoord)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
    CHARACTER(*), INTENT(IN) :: layout
    !! layout of the points, not used; the layout is always VEFC
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the 6 vertices in $x_{iJ}$ format
    !! default is the unit prism
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Jacobi and Ultraspherical parameters
    REAL(DFP), ALLOCATABLE :: nodecoord(:, :)
    !! interpolation points in $x_{iJ}$ format
  END FUNCTION InterpolationPoint_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                  InterpolationPoint_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Fills a preallocated array with interpolation points on a prism.
!
! The points are those of [[InterpolationPoint_Prism]].
! `ans` needs at least `LagrangeDOF_Prism(order)` columns.
! The routine does not allocate memory.
!
! Changes:
!   - 2026-12-14: Implemented. It set `nrow` and `ncol` to 0 before.
!
! Examples
!
! - [test 1](|base|Prism/examples/InterpolationPoint_Prism_test_1.F90)
!
! See also: [[InterpolationPoint_Prism]]

INTERFACE
  MODULE SUBROUTINE InterpolationPoint_Prism_(order, ipType, ans, &
                                 nrow, ncol, layout, xij, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolation points in $x_{iJ}$ format
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    CHARACTER(*), INTENT(IN) :: layout
    !! layout of the points, not used; the layout is always VEFC
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the 6 vertices in $x_{iJ}$ format
    !! default is the unit prism
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Jacobi and Ultraspherical parameters
  END SUBROUTINE InterpolationPoint_Prism_
END INTERFACE

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of the `i`th Lagrange polynomial from
! the interpolation points.
!
! The function builds the Vandermonde matrix `V` at the points `xij`.
! It then solves `V c = e_i` for the coefficients `c`.
! Here `e_i` is the `i`th unit vector.
! [[LagrangeDegree_Prism]] gives the monomial of each coefficient.
!
! @note
! `xij` must have `LagrangeDOF_Prism(order)` columns.
! @endnote
!
! Examples
!
! - [test 2](|base|Prism/examples/LagrangeCoeff_Prism_test_2.F90)
!
! See also: [[LagrangeCoeff_Prism1_]], [[LagrangeCoeff_Prism2]]

INTERFACE LagrangeCoeff_Prism
  MODULE FUNCTION LagrangeCoeff_Prism1(order, i, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 to `SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    REAL(DFP) :: ans(SIZE(xij, 2))
    !! coefficients
  END FUNCTION LagrangeCoeff_Prism1
END INTERFACE LagrangeCoeff_Prism

!----------------------------------------------------------------------------
!                                                   LagrangeCoeff_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of the `i`th Lagrange polynomial from
! the Vandermonde matrix.
!
! The coefficients `c` solve `V c = e_i`.
! Here `V` is the Vandermonde matrix and `e_i` is the `i`th unit vector.
! The routine factorizes a copy of `v`, so `v` stays unchanged.
!
! @note
! `isVandermonde` only selects this specific procedure.
! The routine ignores its value.
! @endnote
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeCoeff_Prism_test_1.F90)
!
! See also: [[LagrangeCoeff_Prism2_]], [[LagrangeCoeff_Prism3]]

INTERFACE LagrangeCoeff_Prism
  MODULE FUNCTION LagrangeCoeff_Prism2(order, i, v, isVandermonde) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, `SIZE(v, 1)` is the number of DOF
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix, square
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! only used to select this procedure, not read
    REAL(DFP) :: ans(SIZE(v, 1))
    !! coefficients
  END FUNCTION LagrangeCoeff_Prism2
END INTERFACE LagrangeCoeff_Prism

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of the `i`th Lagrange polynomial from
! the LU factors of the Vandermonde matrix.
!
! The coefficients `c` solve `V c = e_i`.
! Here `V` is the Vandermonde matrix and `e_i` is the `i`th unit vector.
! Pass the LU factors of `V` in `v` and the pivot array in `ipiv`.
! Both come from `GetLU`.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeCoeff_Prism_test_1.F90)
!
! See also: [[LagrangeCoeff_Prism3_]], [[LagrangeCoeff_Prism2]]

INTERFACE LagrangeCoeff_Prism
  MODULE FUNCTION LagrangeCoeff_Prism3(order, i, v, ipiv) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, `SIZE(v, 1)` is the number of DOF
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix, square
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot array from the LU factorization
    REAL(DFP) :: ans(SIZE(v, 1))
    !! coefficients
  END FUNCTION LagrangeCoeff_Prism3
END INTERFACE LagrangeCoeff_Prism

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the coefficients of all Lagrange polynomials on a prism.
!
! The result is the inverse of the Vandermonde matrix at the points `xij`.
! Column `j` holds the coefficients of the `j`th Lagrange polynomial.
!
! The Vandermonde matrix uses the basis `basisType`:
!
! - `Monomial` (default): the monomials of [[LagrangeDegree_Prism]].
! - `Hierarchical`: the hierarchical triangle basis times the
!   hierarchical line basis.
! - Other values (`Orthogonal`, `Legendre`, `Jacobi`, ...): the Dubiner
!   basis of the triangle times Legendre polynomials in `z`.
!
! The bases other than `Monomial` live on the reference prism `refPrism`
! (default `"UNIT"`), so `xij` must lie in it. `alpha`, `beta` and
! `lambda` are not used.
!
! @note
! `xij` must have `LagrangeDOF_Prism(order)` columns.
! @endnote
!
! Changes:
!   - 2026-12-14: Uses `basisType` and `refPrism`. It always used
!     monomials before.
!
! Examples
!
! - [test 2](|base|Prism/examples/LagrangeCoeff_Prism_test_2.F90)
! - [test 3](|base|Prism/examples/LagrangeCoeff_Prism_test_3.F90)
!
! See also: [[LagrangeCoeff_Prism1]], [[LagrangeCoeff_Prism4_]]

INTERFACE LagrangeCoeff_Prism
  MODULE FUNCTION LagrangeCoeff_Prism4(order, xij, basisType, &
                                    refPrism, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type: `Monomial` (default), `Hierarchical` or an
    !! orthogonal family (Dubiner times Legendre)
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical polynomial parameter, not used
    REAL(DFP) :: ans(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients, one column per Lagrange polynomial
  END FUNCTION LagrangeCoeff_Prism4
END INTERFACE LagrangeCoeff_Prism

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism1_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the coefficients of the `i`th Lagrange polynomial from
! the interpolation points.
!
! The routine builds the Vandermonde matrix `V` at the points `xij`.
! It then solves `V c = e_i` for the coefficients `c`.
! Here `e_i` is the `i`th unit vector.
! The routine writes `c` into the first `tsize` entries of `ans`.
! It does not touch the other entries of `ans`.
!
! @note
! `xij` must have `LagrangeDOF_Prism(order)` columns.
! @endnote
!
! Examples
!
! - [test 2](|base|Prism/examples/LagrangeCoeff_Prism__test_2.F90)
!
! See also: [[LagrangeCoeff_Prism1]], [[LagrangeCoeff_Prism2_]]

INTERFACE LagrangeCoeff_Prism_
  MODULE SUBROUTINE LagrangeCoeff_Prism1_(order, i, xij, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 to `SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients, at least `SIZE(xij, 2)` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `SIZE(xij, 2)`
  END SUBROUTINE LagrangeCoeff_Prism1_
END INTERFACE LagrangeCoeff_Prism_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism2_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the coefficients of the `i`th Lagrange polynomial from
! the Vandermonde matrix.
!
! The coefficients `c` solve `V c = e_i`.
! Here `V` is the Vandermonde matrix and `e_i` is the `i`th unit vector.
! The routine writes `c` into the first `tsize` entries of `ans`.
! It does not touch the other entries of `ans`.
!
! The routine factorizes a copy of `v`, so `v` stays unchanged.
! The routine does not allocate memory.
!
! @note
! `isVandermonde` only selects this specific procedure.
! The routine ignores its value.
! @endnote
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeCoeff_Prism__test_1.F90)
!
! See also: [[LagrangeCoeff_Prism2]], [[LagrangeCoeff_Prism3_]]

INTERFACE LagrangeCoeff_Prism_
  MODULE SUBROUTINE LagrangeCoeff_Prism2_(order, i, v, isVandermonde, &
                                          ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, `SIZE(v, 1)` is the number of DOF
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix, square
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! only used to select this procedure, not read
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients, at least `SIZE(v, 1)` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `SIZE(v, 1)`
  END SUBROUTINE LagrangeCoeff_Prism2_
END INTERFACE LagrangeCoeff_Prism_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Prism3_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Computes the coefficients of the `i`th Lagrange polynomial from
! the LU factors of the Vandermonde matrix.
!
! The coefficients `c` solve `V c = e_i`.
! Here `V` is the Vandermonde matrix and `e_i` is the `i`th unit vector.
! The routine writes `c` into the first `tsize` entries of `ans`.
! It does not touch the other entries of `ans`.
!
! Pass the LU factors of `V` in `v` and the pivot array in `ipiv`.
! Both come from `GetLU`.
! The routine does not allocate memory.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeCoeff_Prism__test_1.F90)
!
! See also: [[LagrangeCoeff_Prism3]], [[LagrangeCoeff_Prism2_]]

INTERFACE LagrangeCoeff_Prism_
  MODULE SUBROUTINE LagrangeCoeff_Prism3_(order, i, v, ipiv, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial, `SIZE(v, 1)` is the number of DOF
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, 1 to `SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix, square
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot array from the LU factorization
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients, at least `SIZE(v, 1)` entries
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written, `SIZE(v, 1)`
  END SUBROUTINE LagrangeCoeff_Prism3_
END INTERFACE LagrangeCoeff_Prism_

!----------------------------------------------------------------------------
!                                                    LagrangeCoeff_Prism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Fills a preallocated matrix with the coefficients of all
! Lagrange polynomials on a prism.
!
! The result is the inverse of the Vandermonde matrix at the points `xij`.
! Column `j` holds the coefficients of the `j`th Lagrange polynomial.
! The routine writes the matrix into `ans(1:nrow, 1:ncol)`.
!
! The Vandermonde matrix uses the basis `basisType`:
!
! - `Monomial` (default): the monomials of [[LagrangeDegree_Prism]].
! - `Hierarchical`: the hierarchical triangle basis times the
!   hierarchical line basis.
! - Other values (`Orthogonal`, `Legendre`, `Jacobi`, ...): the Dubiner
!   basis of the triangle times Legendre polynomials in `z`.
!
! The bases other than `Monomial` live on the reference prism `refPrism`
! (default `"UNIT"`), so `xij` must lie in it. `alpha`, `beta` and
! `lambda` are not used.
!
! @note
! `xij` must have `LagrangeDOF_Prism(order)` columns.
! @endnote
!
! Changes:
!   - 2026-12-14: Uses `basisType` and `refPrism`. It always used
!     monomials before.
!
! Examples
!
! - [test 2](|base|Prism/examples/LagrangeCoeff_Prism__test_2.F90)
!
! See also: [[LagrangeCoeff_Prism4]]

INTERFACE LagrangeCoeff_Prism_
  MODULE SUBROUTINE LagrangeCoeff_Prism4_(order, xij, basisType, &
                               refPrism, alpha, beta, lambda, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in $x_{iJ}$ format, one column per point
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type: `Monomial` (default), `Hierarchical` or an
    !! orthogonal family (Dubiner times Legendre)
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical polynomial parameter, not used
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coefficients, one column per Lagrange polynomial.
    !! The size should be at least `SIZE(xij, 2)` by `SIZE(xij, 2)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE LagrangeCoeff_Prism4_
END INTERFACE LagrangeCoeff_Prism_

!----------------------------------------------------------------------------
!                                                     QuadratureNumber_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-15
! summary: Returns the number of quadrature points of a prism
!
! Returns the number of points of the rule that
! [[QuadraturePoint_Prism3_]] builds for the same orders and types.
! It is the number of triangle points times the number of line points.
!
! For the rule of [[QuadraturePoint_Prism1]], pass the same order and the
! same type twice.
!
! Returns:
!   ans : `INTEGER(I4B)` - number of quadrature points
!
! Examples
!
! - [test 2](|base|Prism/examples/QuadraturePoint_Prism_test_2.F90)
!
! See also: [[QuadratureNumber_Triangle]], [[QuadratureNumber_Line]]

INTERFACE
  MODULE FUNCTION QuadratureNumber_Prism(orderxy, orderz, quadType1, &
                                         quadType2) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: orderxy
    !! order of the integrand in `(x, y)`
    INTEGER(I4B), INTENT(IN) :: orderz
    !! order of the integrand in `z`
    INTEGER(I4B), INTENT(IN) :: quadType1
    !! quadrature point type of the triangle rule
    INTEGER(I4B), INTENT(IN) :: quadType2
    !! quadrature point type of the line rule in `z`
    INTEGER(I4B) :: ans
    !! number of quadrature points
  END FUNCTION QuadratureNumber_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                    QuadraturePoints_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns quadrature points on a prism from the order of the
! integrand.
!
! The rule integrates $x^a y^b z^c$ exactly on the unit prism when
! $a + b \le$ `order` and $c \le$ `order`.
!
! The rule is the product of a triangle rule in `(x, y)` and a line rule
! in `z`. It is built on the unit prism and mapped to `xij`, or to the
! reference prism `refPrism` if `xij` is absent. The weights include the
! jacobian of the map, so they sum to the volume of the prism.
! The map uses the linear shape functions of the prism, so the rule is
! exact for an affine prism only.
!
! The triangle rule is [[QuadraturePoint_Triangle]] of degree `order`.
! The line rule has `QuadratureNumber_Line(order, quadType)` points of
! type `quadType`.
!
! Changes:
!   - 2026-12-14: Implemented. It returned no points before.
!
! Examples
!
! - [test 1](|base|Prism/examples/QuadraturePoint_Prism_test_1.F90)
!
! See also: [[QuadraturePoint_Prism2]]

INTERFACE QuadraturePoint_Prism
  MODULE FUNCTION QuadraturePoint_Prism1(&
    & order, &
    & quadType, &
    & refPrism, &
    & xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    !! If present, `refPrism` is not used.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4
  END FUNCTION QuadraturePoint_Prism1
END INTERFACE QuadraturePoint_Prism

!----------------------------------------------------------------------------
!                                                     QuadraturePoints_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns quadrature points on a prism from the number of
! points.
!
! The argument `nips` gives the total number of quadrature points.
! The function looks for the lowest order, up to 40, whose rule in
! [[QuadraturePoint_Prism1]] has `nips(1)` points, and returns that rule.
!
! If no order gives `nips(1)` points, the function prints an error to
! `stderr` and returns 4 rows and no columns. Use
! [[TensorQuadraturePoint_Prism2]] to choose the points per direction.
!
! Changes:
!   - 2026-12-14: Implemented. It returned no points before.
!
! Examples
!
! - [test 1](|base|Prism/examples/QuadraturePoint_Prism_test_1.F90)
!
! See also: [[QuadraturePoint_Prism1]]

INTERFACE QuadraturePoint_Prism
  MODULE FUNCTION QuadraturePoint_Prism2(&
    & nips, &
    & quadType, &
    & refPrism, &
    & xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! total number of quadrature points in `nips(1)`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    !! If present, `refPrism` is not used.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4
  END FUNCTION QuadraturePoint_Prism2
END INTERFACE QuadraturePoint_Prism

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-15
! summary: Writes quadrature points on a prism from the order of the
! integrand.
!
! Same rule as [[QuadraturePoint_Prism1]], but the caller supplies the
! array `ans`. [[QuadratureNumber_Prism]] gives the number of columns.
!
! Examples
!
! - [test 2](|base|Prism/examples/QuadraturePoint_Prism_test_2.F90)
!
! See also: [[QuadraturePoint_Prism1]], [[QuadraturePoint_Prism3_]]

INTERFACE QuadraturePoint_Prism_
  MODULE SUBROUTINE QuadraturePoint_Prism1_(order, quadType, refPrism, xij, &
                                            ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and one column per node.
    !! Only the first 6 columns, the vertices, are used.
    !! If present, `refPrism` is not used.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4.
    !! It needs at least 4 rows and `QuadratureNumber_Prism` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Prism1_
END INTERFACE QuadraturePoint_Prism_

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-15
! summary: Writes quadrature points on a prism from the number of points.
!
! Same rule as [[QuadraturePoint_Prism2]], but the caller supplies the
! array `ans`.
!
! If no order gives `nips(1)` points, the routine prints an error to
! `stderr` and sets `nrow` and `ncol` to 0.
!
! Examples
!
! - [test 2](|base|Prism/examples/QuadraturePoint_Prism_test_2.F90)
!
! See also: [[QuadraturePoint_Prism2]], [[QuadraturePoint_Prism4_]]

INTERFACE QuadraturePoint_Prism_
  MODULE SUBROUTINE QuadraturePoint_Prism2_(nips, quadType, refPrism, xij, &
                                            ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! total number of quadrature points in `nips(1)`
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and one column per node.
    !! Only the first 6 columns, the vertices, are used.
    !! If present, `refPrism` is not used.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4.
    !! It needs at least 4 rows and `nips(1)` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Prism2_
END INTERFACE QuadraturePoint_Prism_

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-15
! summary: Writes quadrature points on a prism from one order for the
! triangle and one for `z`.
!
! The rule integrates $x^a y^b z^c$ exactly on the unit prism when
! $a + b \le$ `orderxy` and $c \le$ `orderz`.
!
! The rule is the product of the triangle rule of degree `orderxy`
! and a line rule in `z` of degree `orderz`.
! [[QuadratureNumber_Prism]] gives the number of points.
! The points with the same `z` are stored together, lowest `z` first.
!
! The rule is mapped to the prism as in [[QuadraturePoint_Prism1]].
!
! @note
! Above order 20 the triangle has no economical rule and uses the tensor
! product rule, which is slightly inexact for odd orders (issue 1154).
! @endnote
!
! Examples
!
! - [test 2](|base|Prism/examples/QuadraturePoint_Prism_test_2.F90)
!
! See also: [[QuadraturePoint_Prism4_]], [[QuadratureNumber_Prism]]

INTERFACE QuadraturePoint_Prism_
  MODULE SUBROUTINE QuadraturePoint_Prism3_(orderxy, orderz, quadType1, &
                                            quadType2, refPrism, xij, &
                                            alpha, beta, lambda, ans, &
                                            nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: orderxy
    !! order of the integrand in `(x, y)`
    INTEGER(I4B), INTENT(IN) :: orderz
    !! order of the integrand in `z`
    INTEGER(I4B), INTENT(IN) :: quadType1
    !! quadrature point type of the triangle rule
    INTEGER(I4B), INTENT(IN) :: quadType2
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and one column per node.
    !! Only the first 6 columns, the vertices, are used.
    !! If present, `refPrism` is not used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta
    !! Jacobi parameters of the line rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter of the line rule
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4.
    !! It needs at least 4 rows and `QuadratureNumber_Prism` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Prism3_
END INTERFACE QuadraturePoint_Prism_

!----------------------------------------------------------------------------
!                                                     QuadraturePoint_Prism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2026-12-15
! summary: Writes quadrature points on a prism from the number of points
! of the triangle and the number of points in `z`.
!
! The rule is the product of the triangle rule with `nipsxy(1)` points
! and a line rule in `z` with `nipsz(1)` points.
! The points with the same `z` are stored together, lowest `z` first.
!
! The triangle has no rule for some numbers of points, for example 5.
! In that case the routine prints an error to `stderr` and sets `nrow`
! and `ncol` to 0. [[QuadratureNumber_Triangle]] gives valid numbers.
!
! The rule is mapped to the prism as in [[QuadraturePoint_Prism1]].
!
! Examples
!
! - [test 2](|base|Prism/examples/QuadraturePoint_Prism_test_2.F90)
!
! See also: [[QuadraturePoint_Prism3_]]

INTERFACE QuadraturePoint_Prism_
  MODULE SUBROUTINE QuadraturePoint_Prism4_(nipsxy, nipsz, quadType1, &
                                            quadType2, refPrism, xij, &
                                            alpha, beta, lambda, ans, &
                                            nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: nipsxy(1)
    !! number of quadrature points of the triangle
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of quadrature points in `z`
    INTEGER(I4B), INTENT(IN) :: quadType1
    !! quadrature point type of the triangle rule
    INTEGER(I4B), INTENT(IN) :: quadType2
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and one column per node.
    !! Only the first 6 columns, the vertices, are used.
    !! If present, `refPrism` is not used.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta
    !! Jacobi parameters of the line rule
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter of the line rule
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4.
    !! It needs at least 4 rows and `nipsxy(1) * nipsz(1)` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Prism4_
END INTERFACE QuadraturePoint_Prism_

!----------------------------------------------------------------------------
!                                               TensorQuadraturePoints_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns tensor-product quadrature points on a prism from the
! order of the integrand.
!
! The rule integrates $x^a y^b z^c$ exactly on the unit prism when
! $a + b \le$ `order` and $c \le$ `order`.
! All three directions use one-dimensional rules.
!
! The rule is the product of a triangle rule in `(x, y)` and a line rule
! in `z`. It is built on the unit prism and mapped to `xij`, or to the
! reference prism `refPrism` if `xij` is absent. The weights include the
! jacobian of the map, so they sum to the volume of the prism.
! The map uses the linear shape functions of the prism, so the rule is
! exact for an affine prism only.
!
! The triangle rule is the collapsed rule of
! [[TensorQuadraturePoint_Triangle]] with
! `nipsy = 1 + (order + 1) / 2` and `nipsx = nipsy + 1` points.
! The line rule has `QuadratureNumber_Line(order, quadType)` points.
!
! Changes:
!   - 2026-12-14: Implemented. It returned no points before.
!
! Examples
!
! - [test 1](|base|Prism/examples/QuadraturePoint_Prism_test_1.F90)
!
! See also: [[TensorQuadraturePoint_Prism2]]

INTERFACE TensorQuadraturePoint_Prism
  MODULE FUNCTION TensorQuadraturePoint_Prism1(order, quadType, &
    & refPrism, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    !! If present, `refPrism` is not used.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4
  END FUNCTION TensorQuadraturePoint_Prism1
END INTERFACE TensorQuadraturePoint_Prism

!----------------------------------------------------------------------------
!                                            TensorQuadraturePoints_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns tensor-product quadrature points on a prism from the
! number of points in each direction.
!
! The triangle rule is the collapsed rule of
! [[TensorQuadraturePoint_Triangle]] with `nipsx` Gauss-Lobatto points
! (exact to degree `2 nipsx - 3`) and `nipsy` Gauss-Jacobi-Radau points
! (exact to degree `2 nipsy - 2`). The line rule in `z` has `nipsz`
! points of type `quadType`. The result has
! `nipsx * nipsy * nipsz` points.
!
! The rule is the product of a triangle rule in `(x, y)` and a line rule
! in `z`. It is built on the unit prism and mapped to `xij`, or to the
! reference prism `refPrism` if `xij` is absent. The weights include the
! jacobian of the map, so they sum to the volume of the prism.
! The map uses the linear shape functions of the prism, so the rule is
! exact for an affine prism only.
!
! Changes:
!   - 2026-12-14: Implemented. It returned no points before.
!
! Examples
!
! - [test 1](|base|Prism/examples/QuadraturePoint_Prism_test_1.F90)
!
! See also: [[TensorQuadraturePoint_Prism1]]

INTERFACE TensorQuadraturePoint_Prism
  MODULE FUNCTION TensorQuadraturePoint_Prism2( &
    & nipsx, &
    & nipsy, &
    & nipsz, &
    & quadType, &
    & refPrism, &
    & xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of integration points in the x direction
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of integration points in the y direction
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of integration points in the z direction
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type of the line rule in `z`
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    !! If present, `refPrism` is not used.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points in rows 1 to 3 and weights in row 4
  END FUNCTION TensorQuadraturePoint_Prism2
END INTERFACE TensorQuadraturePoint_Prism

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns all Lagrange polynomials evaluated at one point.
!
! The result is a vector with one value per Lagrange polynomial.
!
! The Lagrange polynomials are written in the basis `basisType`, with
! the coefficients of [[LagrangeCoeff_Prism4]]. The basis changes the
! round-off only, not the polynomials. If `coeff` is present and
! `firstCall` is true (the default), the coefficients are computed and
! stored in `coeff`. With `firstCall` false, the given `coeff` is used.
!
! The points `x` and `xij` must lie in the reference prism `refPrism`
! (default `"UNIT"`) when `basisType` is not `Monomial`.!
! Changes:
!   - 2026-12-14: Implemented. It printed an error and gave no values
!     before.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeEvalAll_Prism_test_1.F90)
!
! See also: [[LagrangeEvalAll_Prism1_]], [[LagrangeEvalAll_Prism2]]

INTERFACE LagrangeEvalAll_Prism
  MODULE FUNCTION LagrangeEvalAll_Prism1( &
    & order, &
    & x, &
    & xij, &
    & refPrism, &
    & coeff, &
    & firstCall, &
    & basisType, &
    & alpha, &
    & beta, &
    & lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(3)
    !! evaluation point.
    !! `x(1)` is the x coordinate.
    !! `x(2)` is the y coordinate.
    !! `x(3)` is the z coordinate.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points, one column per point.
    !! It has 3 rows.
    !! The number of columns equals the number of degrees of freedom.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the function computes `coeff`.
    !! If false, the function uses the given `coeff`.
    !! Default is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type, default is monomials
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter, not used
    REAL(DFP) :: ans(SIZE(xij, 2))
    !! values of the Lagrange polynomials at `x`
  END FUNCTION LagrangeEvalAll_Prism1
END INTERFACE LagrangeEvalAll_Prism

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Fills a preallocated vector with all Lagrange polynomials
! evaluated at one point.
!
! This routine does the same as [[LagrangeEvalAll_Prism1]], but it
! writes into `ans` and returns the used size in `tsize`.
!
! `tsize` is `SIZE(xij, 2)`.!
! Changes:
!   - 2026-12-14: Implemented. It printed an error and gave no values
!     before.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeEvalAll_Prism_test_1.F90)
!
! See also: [[LagrangeEvalAll_Prism1]]

INTERFACE LagrangeEvalAll_Prism_
  MODULE SUBROUTINE LagrangeEvalAll_Prism1_(order, x, xij, ans, tsize, &
                   refPrism, coeff, firstCall, basisType, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(3)
    !! evaluation point.
    !! `x(1)` is the x coordinate.
    !! `x(2)` is the y coordinate.
    !! `x(3)` is the z coordinate.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points, one column per point.
    !! It has 3 rows.
    !! The number of columns equals the number of degrees of freedom.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! values of the Lagrange polynomials at `x`.
    !! The size should be at least `SIZE(xij, 2)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `ans`, equal to `SIZE(xij, 2)`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine computes `coeff`.
    !! If false, the routine uses the given `coeff`.
    !! Default is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type, default is monomials
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter, not used
  END SUBROUTINE LagrangeEvalAll_Prism1_
END INTERFACE LagrangeEvalAll_Prism_

!----------------------------------------------------------------------------
!                                                LagrangeEvalAll_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns all Lagrange polynomials evaluated at several points.
!
! The result is a matrix. Each row belongs to one evaluation point in `x`.
! Each column belongs to one Lagrange polynomial.
!
! The Lagrange polynomials are written in the basis `basisType`, with
! the coefficients of [[LagrangeCoeff_Prism4]]. The basis changes the
! round-off only, not the polynomials. If `coeff` is present and
! `firstCall` is true (the default), the coefficients are computed and
! stored in `coeff`. With `firstCall` false, the given `coeff` is used.
!
! The points `x` and `xij` must lie in the reference prism `refPrism`
! (default `"UNIT"`) when `basisType` is not `Monomial`.!
! Changes:
!   - 2026-12-14: Implemented. It printed an error and gave no values
!     before.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeEvalAll_Prism_test_1.F90)
!
! See also: [[LagrangeEvalAll_Prism2_]], [[LagrangeEvalAll_Prism1]]

INTERFACE LagrangeEvalAll_Prism
  MODULE FUNCTION LagrangeEvalAll_Prism2( &
    & order, &
    & x, &
    & xij, &
    & refPrism, &
    & coeff, &
    & firstCall, &
    & basisType, &
    & alpha, &
    & beta, &
    & lambda &
    & ) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Point of evaluation
    !! x(1, :) is x coord
    !! x(2, :) is y coord
    !! x(3, :) is z coord
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! UNIT *default
    !! BIUNIT
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the function computes `coeff`.
    !! If false, the function uses the given `coeff`.
    !! Default is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type, default is monomials
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter, not used
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2))
    !! values of the Lagrange polynomials.
    !! Row `i` is the evaluation point `i`.
    !! Column `j` is the Lagrange polynomial `j`.
  END FUNCTION LagrangeEvalAll_Prism2
END INTERFACE LagrangeEvalAll_Prism

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Fills a preallocated matrix with all Lagrange polynomials
! evaluated at several points.
!
! This routine does the same as [[LagrangeEvalAll_Prism2]], but it
! writes into `ans` and returns the used size in `nrow` and `ncol`.
!
! `nrow` is `SIZE(x, 2)` and `ncol` is `SIZE(xij, 2)`.!
! Changes:
!   - 2026-12-14: Implemented. It printed an error and gave no values
!     before.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeEvalAll_Prism_test_1.F90)
!
! See also: [[LagrangeEvalAll_Prism2]]

INTERFACE LagrangeEvalAll_Prism_
  MODULE SUBROUTINE LagrangeEvalAll_Prism2_(order, x, xij, ans, nrow, ncol, &
                   refPrism, coeff, firstCall, basisType, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! evaluation points, one column per point.
    !! `x(1, :)` holds the x coordinates.
    !! `x(2, :)` holds the y coordinates.
    !! `x(3, :)` holds the z coordinates.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points, one column per point
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! values of the Lagrange polynomials.
    !! Row `i` is the evaluation point `i`.
    !! Column `j` is the Lagrange polynomial `j`.
    !! The size should be at least `SIZE(x, 2)` by `SIZE(xij, 2)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine computes `coeff`.
    !! If false, the routine uses the given `coeff`.
    !! Default is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type, default is monomials
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter, not used
  END SUBROUTINE LagrangeEvalAll_Prism2_
END INTERFACE LagrangeEvalAll_Prism_

!----------------------------------------------------------------------------
!                                       LagrangeGradientEvalAll_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns the gradients of all Lagrange polynomials at several
! points.
!
! This function returns the gradient of every Lagrange polynomial at
! every point in `x`. `ans(i, j, k)` is the derivative along coordinate
! `k` of polynomial `j` at point `i`.
!
! The Lagrange polynomials are written in the basis `basisType`, with
! the coefficients of [[LagrangeCoeff_Prism4]]. The basis changes the
! round-off only, not the polynomials. If `coeff` is present and
! `firstCall` is true (the default), the coefficients are computed and
! stored in `coeff`. With `firstCall` false, the given `coeff` is used.
!
! The points `x` and `xij` must lie in the reference prism `refPrism`
! (default `"UNIT"`) when `basisType` is not `Monomial`.!
! Changes:
!   - 2026-12-14: Implemented. It printed an error and gave no values
!     before.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeGradientEvalAll_Prism_test_1.F90)
!
! See also: [[LagrangeEvalAll_Prism1]]

INTERFACE LagrangeGradientEvalAll_Prism
  MODULE FUNCTION LagrangeGradientEvalAll_Prism1( &
    & order, &
    & x, &
    & xij, &
    & refPrism, &
    & coeff, &
    & firstCall, &
    & basisType, &
    & alpha, &
    & beta, &
    & lambda &
    & ) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Point of evaluation
    !! x(1, :) is x coord
    !! x(2, :) is y coord
    !! x(3, :) is z coord
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! UNIT *default
    !! BIUNIT
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine computes `coeff`.
    !! If false, the routine uses the given `coeff`.
    !! Default is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type, default is monomials
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter, not used
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2), 3)
    !! gradients of the Lagrange polynomials.
    !! The first index is the evaluation point.
    !! The second index is the Lagrange polynomial number.
    !! The third index is the spatial direction.
  END FUNCTION LagrangeGradientEvalAll_Prism1
END INTERFACE LagrangeGradientEvalAll_Prism

!----------------------------------------------------------------------------
!                                      LagrangeGradientEvalAll_Prism_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-23
! summary: Gets the gradients of all Lagrange polynomials at several
! points, without allocating.
!
! This routine writes the gradient of every Lagrange polynomial at every
! point of `x` into the preallocated array `ans`, as
! [[LagrangeGradientEvalAll_Prism1]] does.
! `dim1` is `SIZE(x, 2)`, `dim2` is `SIZE(xij, 2)` and `dim3` is 3.!
! Changes:
!   - 2026-12-14: Implemented. It printed an error and gave no values
!     before.
!
! Examples
!
! - [test 1](|base|Prism/examples/LagrangeGradientEvalAll_Prism_test_1.F90)
!
! See also: [[LagrangeGradientEvalAll_Prism1]]

INTERFACE LagrangeGradientEvalAll_Prism_
  MODULE SUBROUTINE LagrangeGradientEvalAll_Prism1_(order, x, xij, ans, &
       dim1, dim2, dim3, refPrism, coeff, firstCall, basisType, alpha, beta, &
                                                    lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Point of evaluation
    !! x(1, :) is x coord
    !! x(2, :) is y coord
    !! x(3, :) is z coord
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradients of the Lagrange polynomials.
    !! The first index is the evaluation point.
    !! The second index is the Lagrange polynomial number.
    !! The third index is the spatial direction.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! `SIZE(x, 2)`, `SIZE(xij, 2)` and 3
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients of the Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine computes `coeff`.
    !! If false, the routine uses the given `coeff`.
    !! Default is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! basis type, default is monomials
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter, not used
  END SUBROUTINE LagrangeGradientEvalAll_Prism1_
END INTERFACE LagrangeGradientEvalAll_Prism_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PrismInterpolationUtility
