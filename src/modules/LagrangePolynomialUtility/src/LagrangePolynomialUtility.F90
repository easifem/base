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
! summary: Nodal polynomial construction and evaluation on reference elements.
!
! Utilities for Lagrange polynomials on reference elements.
! They count degrees of freedom, build interpolation points, and compute
! the coefficients of the nodal basis.
! They also evaluate the basis and its gradients.
!
! Point arrays store one point per column. Degree tables store one
! monomial per row and one coordinate per column. Basis values use one row
! per point and one column per basis function. Gradients add a last axis
! for the coordinate direction.
!
! Each nodal basis function is one at its own node and zero at the other
! nodes. The coefficient matrix `C` of the basis satisfies the relation
! below. Here `V` is the Vandermonde matrix at the nodes.
!
! Formula:
!   $$V C=I,\quad\ell_j(x_i)=\delta_{ij}$$

MODULE LagrangePolynomialUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: LagrangeDOF
PUBLIC :: LagrangeInDOF
PUBLIC :: LagrangeDegree

PUBLIC :: EquidistancePoint
PUBLIC :: EquidistancePoint_

PUBLIC :: LagrangeVandermonde
PUBLIC :: LagrangeVandermonde_

PUBLIC :: InterpolationPoint
PUBLIC :: InterpolationPoint_

PUBLIC :: LagrangeCoeff
PUBLIC :: LagrangeCoeff_

PUBLIC :: LagrangeEvalAll
PUBLIC :: LagrangeEvalAll_

PUBLIC :: LagrangeGradientEvalAll
PUBLIC :: LagrangeGradientEvalAll_

!----------------------------------------------------------------------------
!                                                   LagrangeDOF@BasisMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count total Lagrange interpolation DOFs.
!
! Returns the number of Lagrange degrees of freedom of an element of
! degree `order`.
!
! The count follows the element topology. A `Point` element has one degree
! of freedom. If the element type is not supported, the result is 0.
!
! Returns:
!   ans : INTEGER(I4B) - total number of degrees of freedom
!
! Formula:
!   $$N_{\mathrm{line}}=p+1$$
!
! This is the count for a `Line` element of degree `p`.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeDOF_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeDOF_test_2.F90)
!
! See also: [[LagrangeInDOF]]

INTERFACE LagrangeDOF
  MODULE PURE FUNCTION LagrangeDOF1(order, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, such as `Line` or `Triangle`
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION LagrangeDOF1
END INTERFACE LagrangeDOF

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count total Lagrange interpolation DOFs.
!
! Returns the number of Lagrange degrees of freedom of an element.
! The polynomial degree can differ in each direction.
!
! The element type decides which of `p`, `q` and `r` matter.
!
! 1. `Line`, `Triangle`, `Tetrahedron`, `Prism` and `Pyramid` use only `p`.
! 2. `Quadrangle` uses `p` and `q`.
! 3. `Hexahedron` uses `p`, `q` and `r`.
!
! A `Point` element always has one degree of freedom. If the element type
! is not supported, the result is 0.
!
! Returns:
!   ans : INTEGER(I4B) - total number of degrees of freedom
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeDOF_test_2.F90)
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeDOF_test_3.F90)
!
! See also: [[LagrangeInDOF]]

INTERFACE LagrangeDOF
  MODULE PURE FUNCTION LagrangeDOF2(p, q, r, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! polynomial degree in the x, y and z direction
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, such as `Quadrangle` or `Hexahedron`
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION LagrangeDOF2
END INTERFACE LagrangeDOF

!----------------------------------------------------------------------------
!                                                 LagrangeInDOF@BasisMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Count interior Lagrange interpolation DOFs.
!
! Returns the number of interior Lagrange degrees of freedom of an
! element of degree `order`.
!
! Interior degrees of freedom belong to the element itself. They do not
! belong to its vertices, edges or faces. A `Point` element has none.
!
! For `order` less than 1 the result is 0 for every element type. The
! constant function is not counted as an interior function. An unknown
! element type also gives 0.
!
! Returns:
!   ans : INTEGER(I4B) - number of interior degrees of freedom
!
! Formula:
!   $$N_{\mathrm{line,int}}=\max(p-1,0)$$
!
! This is the count for a `Line` element of degree `p`.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeInDOF_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeInDOF_test_2.F90)
!
! See also: [[LagrangeDOF]]

INTERFACE
  MODULE PURE FUNCTION LagrangeInDOF(order, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, such as `Line` or `Triangle`
    INTEGER(I4B) :: ans
    !! number of interior degrees of freedom
  END FUNCTION LagrangeInDOF
END INTERFACE

!----------------------------------------------------------------------------
!                                                           LagrangeDegree
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Return the monomial exponent table for an element.
!
! Returns the table of monomial exponents of the Lagrange polynomial
! space of degree `order` on an element.
!
! Each row of the table is one monomial. Each column is one coordinate.
! Entry `ans(j, k)` is the power of coordinate `k` in monomial `j`.
! The table has `LagrangeDOF(order, elemType)` rows. For a `Point`
! element it has size 1 by 1 with exponent 0: the constant monomial.
!
! @note
! The Lagrange functions of a pyramid are not polynomials, so its table is
! empty and has size 0 by 3. See [[LagrangeDegree_Pyramid]].
! For an unknown element type the table has size 0 by 0.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - allocatable table, monomials by coordinates
!
! Formula:
!   $$m_j(x)=\prod_{k=1}^{d}x_k^{a_{jk}}$$
!
! Here `a_{jk}` is `ans(j, k)`.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeDegree_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeDegree_test_2.F90)
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeDegree_test_3.F90)
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeDegree_test_4.F90)
!
! See also: [[LagrangeVandermonde]], [[LagrangeDOF]]

INTERFACE
  MODULE PURE FUNCTION LagrangeDegree(order, elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, such as `Line`, `Triangle` or `Quadrangle`
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! exponent table, monomials by coordinates
  END FUNCTION LagrangeDegree
END INTERFACE

!----------------------------------------------------------------------------
!                                                       LagrangeVandermonde
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the monomial Vandermonde matrix for an element.
!
! Returns the monomial Vandermonde matrix of the given points for a
! Lagrange element of degree `order`.
!
! Entry `ans(i, j)` is the `j`-th monomial of the element evaluated at the
! `i`-th point. The result has `SIZE(xij, 2)` rows. It has one column per
! monomial, which is `LagrangeDOF(order, elemType)`.
! For a `Point` element the result is one column of ones.
!
! @note
! Monomials do not work for pyramids. For them the result is all zeros.
! Use [[OrthogonalBasis_Pyramid]] instead.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - allocatable matrix of points by monomials
!
! Formula:
!   $$V_{ij}=\prod_{k=1}^{d}x_{ki}^{a_{jk}}$$
!
! Here `x_{ki}` is `xij(k, i)`. The exponent `a_{jk}` comes from
! [[LagrangeDegree]].
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeVandermonde_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeVandermonde_test_2.F90)
!
! See also: [[LagrangeVandermonde_]]

INTERFACE
  MODULE PURE FUNCTION LagrangeVandermonde(xij, order, elemType) &
    RESULT(ans)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points, one point per column
    !! `SIZE(xij, 1)` is the number of coordinates
    !! `SIZE(xij, 2)` is the number of points
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree, see [[LagrangeDegree]]
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, such as `Line` or `Triangle`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Vandermonde matrix
    !! rows are points, columns are monomials
  END FUNCTION LagrangeVandermonde
END INTERFACE

!----------------------------------------------------------------------------
!                                                       LagrangeVandermonde
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the monomial Vandermonde matrix for an element.
!
! Fills `ans` with the monomial Vandermonde matrix of the given points
! for a Lagrange element of degree `order`.
!
! Entry `ans(i, j)` is the `j`-th monomial of the element evaluated at the
! `i`-th point. The routine writes only the leading `nrow` by `ncol`
! block of `ans`.
! For a `Point` element `ncol` is 1 and the column holds ones. Then
! `xij` may have no rows.
!
! @note
! `ans` must be at least `SIZE(xij, 2)` by `LagrangeDOF(order, elemType)`.
! The routine does not check this.
! @endnote
!
! @note
! Monomials do not work for pyramids. For them `ncol` is 0.
! Use [[OrthogonalBasis_Pyramid]] instead.
! For an unknown element type `ncol` is 0 too.
! @endnote
!
! Formula:
!   $$V_{ij}=\prod_{k=1}^{d}x_{ki}^{a_{jk}}$$
!
! Here `x_{ki}` is `xij(k, i)`. The exponent `a_{jk}` comes from
! [[LagrangeDegree]].
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeVandermonde__test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeVandermonde__test_2.F90)
!
! See also: [[LagrangeVandermonde2_]], [[LagrangeVandermonde]]

INTERFACE LagrangeVandermonde_
  MODULE PURE SUBROUTINE LagrangeVandermonde1_(xij, order, elemType, ans, &
                                               nrow, ncol)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points, one point per column
    !! `SIZE(xij, 1)` is the number of coordinates
    !! `SIZE(xij, 2)` is the number of points
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial degree, see [[LagrangeDegree]]
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, such as `Line` or `Triangle`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Vandermonde matrix
    !! rows are points, columns are monomials
    !! the routine fills only the leading `nrow` by `ncol` block
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow = SIZE(xij, 2)`, the number of points
    !! `ncol` is the number of monomials, `LagrangeDOF(order, elemType)`
  END SUBROUTINE LagrangeVandermonde1_
END INTERFACE LagrangeVandermonde_

!----------------------------------------------------------------------------
!                                                       LagrangeVandermonde
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Build the monomial Vandermonde matrix from an exponent table.
!
! Fills `ans` with the monomial Vandermonde matrix of the given points.
! The monomial exponents come from the table `degree`.
!
! Entry `ans(i, j)` is the `j`-th monomial evaluated at the `i`-th point.
! The routine writes only the leading `nrow` by `ncol` block of `ans`.
!
! The number of coordinates is `SIZE(degree, 2)`. It must be 1, 2 or 3.
! For any other value `ncol` is 0 and the routine does not change `ans`.
! This happens for the empty table of an unknown element type.
!
! @note
! `ans` must be at least `SIZE(xij, 2)` by `SIZE(degree, 1)`. The routine
! does not check this.
! @endnote
!
! Formula:
!   $$V_{ij}=\prod_{k=1}^{d}x_{ki}^{a_{jk}}$$
!
! Here `x_{ki}` is `xij(k, i)` and `a_{jk}` is `degree(j, k)`.
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeVandermonde__test_2.F90)
!
! See also: [[LagrangeVandermonde1_]], [[LagrangeDegree]]

INTERFACE LagrangeVandermonde_
  MODULE PURE SUBROUTINE LagrangeVandermonde2_(xij, degree, ans, nrow, ncol)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points, one point per column
    !! `SIZE(xij, 1)` is the number of coordinates
    !! `SIZE(xij, 2)` is the number of points
    INTEGER(I4B), INTENT(IN) :: degree(:, :)
    !! monomial exponents, one monomial per row
    !! `degree(j, k)` is the power of coordinate `k` in monomial `j`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Vandermonde matrix
    !! rows are points, columns are monomials
    !! the routine fills only the leading `nrow` by `ncol` block
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow = SIZE(xij, 2)`, the number of points
    !! `ncol = SIZE(degree, 1)`, the number of monomials
  END SUBROUTINE LagrangeVandermonde2_
END INTERFACE LagrangeVandermonde_

!----------------------------------------------------------------------------
!                                                          EquidistancePoint
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns equally spaced interpolation points of an element.
!
! Returns the points as columns of an allocated array.
! The number of points is `LagrangeDOF(order, elemType)`.
! The points come in the order vertices, edges, faces, then interior.
!
! The element shape follows from the topology of `elemType`.
! It can be a point, line, triangle, quadrangle, tetrahedron, hexahedron,
! prism or pyramid.
!
! If `xij` is absent, the points lie on the reference element.
! The reference elements are the biunit line, the unit triangle,
! the biunit quadrangle, the unit tetrahedron, the biunit hexahedron,
! the unit prism, and the biunit pyramid.
!
! If `xij` is present, it holds the vertices of the element.
! Then the points lie on the element described by `xij`.
! The number of rows of the result is `SIZE(xij, 1)`.
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE(:, :) - points, one per column
!
! Changes:
!   - 2026-12-22: Pyramids are supported.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/EquidistancePoint_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/EquidistancePoint_test_2.F90)
!   point, line, triangle, quadrangle, tetrahedron and hexahedron,
!   with and without `xij`
! - [test 3](|base|LagrangePolynomialUtility/examples/EquidistancePoint_test_3.F90)
!   prism and pyramid
!
! See also: [[EquidistancePoint_]], [[InterpolationPoint]]

INTERFACE
  MODULE FUNCTION EquidistancePoint(order, elemType, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the element, one vertex per column.
    !! The number of rows is the spatial dimension.
    !! Default: the reference element.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Points, one per column.
    !! The number of columns is `LagrangeDOF(order, elemType)`.
    !! The number of rows is the spatial dimension.
  END FUNCTION EquidistancePoint
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes equally spaced interpolation points into an array.
!
! Writes the points as columns of `ans`.
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `nrow` and `ncol`.
! The routine changes only `ans(1:nrow, 1:ncol)`. Other entries stay
! unchanged.
!
! The number of points is `LagrangeDOF(order, elemType)`.
! The points come in the order vertices, edges, faces, then interior.
!
! If `xij` is absent, the points lie on the reference element.
! The reference elements are the biunit line, the unit triangle,
! the biunit quadrangle, the unit tetrahedron, the biunit hexahedron,
! the unit prism, and the biunit pyramid.
!
! If `xij` is present, it holds the vertices of the element.
! Then `nrow` is `SIZE(xij, 1)`.
!
! @note
! For a `Point` element without `xij`, the routine sets `nrow` and `ncol`
! to 0.
! @endnote
!
! Changes:
!   - 2026-12-22: Pyramids are supported.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/EquidistancePoint__test_1.F90)
! - [test 3](|base|LagrangePolynomialUtility/examples/EquidistancePoint_test_3.F90)
!   prism and pyramid
!
! See also: [[EquidistancePoint]], [[InterpolationPoint_]]

INTERFACE
  MODULE SUBROUTINE EquidistancePoint_(order, elemType, ans, nrow, ncol, xij)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Points, one per column.
    !! It needs at least `nrow` rows and `LagrangeDOF(order, elemType)`
    !! columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the element, one vertex per column.
    !! Default: the reference element.
  END SUBROUTINE EquidistancePoint_
END INTERFACE

!----------------------------------------------------------------------------
!                                                         InterpolationPoint
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns interpolation points of an element for a point family.
!
! Returns the points as columns of an allocated array.
! The number of points is `LagrangeDOF(order, elemType)`.
! The argument `ipType` selects the family of points.
! The argument `layout` selects the order of the points.
!
! If `xij` is absent, the points lie on the reference element.
! The reference elements are the biunit line, the unit triangle,
! the biunit quadrangle, the unit tetrahedron, the biunit hexahedron,
! the unit prism, and the biunit pyramid.
!
! If `xij` is present, it holds the vertices of the element.
! The number of rows of the result is `SIZE(xij, 1)`.
!
! The arguments `alpha`, `beta` and `lambda` set the parameters of the
! Jacobi and ultraspherical families.
!
! @note
! The element type decides which values of `layout` are valid.
! @endnote
!
! @note
! A pyramid needs `ipType = Equidistance` or a Lobatto type. See
! [[InterpolationPoint_Pyramid]]. For another type, the routine prints an
! error message and returns a 0 by 0 array.
! @endnote
!
! @note
! A point element has one point, the first column of `xij`.
! Without `xij`, the result for a point is a 0 by 0 array.
! @endnote
!
! Returns:
!   ans : REAL(DFP), ALLOCATABLE(:, :) - points, one per column
!
! Changes:
!   - 2026-12-22: Pyramids are supported for `Equidistance`.
!   - 2026-12-23: Pyramids are supported for the Lobatto types.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/InterpolationPoint_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/InterpolationPoint_test_2.F90)
! - [test 3](|base|LagrangePolynomialUtility/examples/InterpolationPoint_test_3.F90)
! - [test 4](|base|LagrangePolynomialUtility/examples/InterpolationPoint_test_4.F90)
!   point element
!
! See also: [[InterpolationPoint_]], [[EquidistancePoint]]

INTERFACE
  MODULE FUNCTION InterpolationPoint(order, elemType, ipType, xij, layout, &
                                     alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Family of points. The values are
    !! `Equidistance`, `GaussLegendre`, `GaussLegendreLobatto`,
    !! `GaussChebyshev`, `GaussChebyshevLobatto`, `GaussJacobi`,
    !! `GaussJacobiLobatto`, `GaussUltraspherical`, and
    !! `GaussUltrasphericalLobatto`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the element, one vertex per column.
    !! The number of rows is the spatial dimension.
    !! Default: the reference element.
    CHARACTER(*), INTENT(IN) :: layout
    !! Order of the points.
    !! `"VEFC"` is vertices, edges, faces, then cell.
    !! `"INCREASING"` and `"DECREASING"` are increasing and decreasing order.
    !! `"XYZ"` runs first along x, then y, then z.
    !! `"YXZ"` runs first along y, then x, then z.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Parameters of the Jacobi and ultraspherical families.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! Points, one per column.
    !! The number of columns is `LagrangeDOF(order, elemType)`.
  END FUNCTION InterpolationPoint
END INTERFACE

!----------------------------------------------------------------------------
!                                                         InterpolationPoint
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes interpolation points for a point family into an array.
!
! Writes the points as columns of `ans`.
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `nrow` and `ncol`.
! The routine changes only `ans(1:nrow, 1:ncol)`. Other entries stay
! unchanged.
!
! The number of points is `LagrangeDOF(order, elemType)`.
! The argument `ipType` selects the family of points.
! The argument `layout` selects the order of the points.
!
! If `xij` is absent, the points lie on the reference element.
! The reference elements are the biunit line, the unit triangle,
! the biunit quadrangle, the unit tetrahedron, the biunit hexahedron,
! the unit prism, and the biunit pyramid.
!
! If `xij` is present, it holds the vertices of the element.
!
! The arguments `alpha`, `beta` and `lambda` set the parameters of the
! Jacobi and ultraspherical families.
!
! @note
! The element type decides which values of `layout` are valid.
! @endnote
!
! @note
! A pyramid needs `ipType = Equidistance` or a Lobatto type. See
! [[InterpolationPoint_Pyramid]]. For another type, the routine prints an
! error message and sets `nrow` and `ncol` to 0.
! @endnote
!
! @note
! A point element has one point. The routine sets `ncol` to 1 and
! copies only the first column of `xij`.
! Without `xij`, it sets `nrow` and `ncol` to 0.
! @endnote
!
! Changes:
!   - 2026-12-22: Pyramids are supported for `Equidistance`.
!   - 2026-12-23: Pyramids are supported for the Lobatto types.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/InterpolationPoint__test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/InterpolationPoint__test_2.F90)
! - [test 3](|base|LagrangePolynomialUtility/examples/InterpolationPoint_test_3.F90)
!   prism and pyramid
! - [test 4](|base|LagrangePolynomialUtility/examples/InterpolationPoint_test_4.F90)
!   point element
!
! See also: [[InterpolationPoint]], [[EquidistancePoint_]]

INTERFACE
 MODULE SUBROUTINE InterpolationPoint_(order, elemType, ipType, xij, layout, &
                                        alpha, beta, lambda, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: ipType
    !! Family of points. The values are
    !! `Equidistance`, `GaussLegendre`, `GaussLegendreLobatto`,
    !! `GaussChebyshev`, `GaussChebyshevLobatto`, `GaussJacobi`,
    !! `GaussJacobiLobatto`, `GaussUltraspherical`, and
    !! `GaussUltrasphericalLobatto`.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Points, one per column.
    !! It needs at least `nrow` rows and `LagrangeDOF(order, elemType)`
    !! columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`.
    CHARACTER(*), INTENT(IN) :: layout
    !! Order of the points.
    !! `"VEFC"` is vertices, edges, faces, then cell.
    !! `"INCREASING"` and `"DECREASING"` are increasing and decreasing order.
    !! `"XYZ"` runs first along x, then y, then z.
    !! `"YXZ"` runs first along y, then x, then z.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! Vertex coordinates of the element, one vertex per column.
    !! Default: the reference element.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Parameters of the Jacobi and ultraspherical families.
  END SUBROUTINE InterpolationPoint_
END INTERFACE

!----------------------------------------------------------------------------
!                                                           LagrangeCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the monomial coefficients of one Lagrange polynomial.
!
! Returns the coefficients of the `i`-th Lagrange polynomial.
! The coefficients refer to the monomial basis.
! The polynomial equals 1 at the `i`-th point of `xij` and 0 at the other
! points.
!
! The result `c` solves `V c = e`.
! Here `V` is the Vandermonde matrix at the points `xij`.
! The vector `e` has a 1 at position `i` and 0 elsewhere.
!
! This routine is the `i` form of the generic interface `LagrangeCoeff`.
!
! @note
! For a pyramid, the coefficients refer to the orthogonal basis of the
! biunit pyramid, not to monomials. See [[OrthogonalBasis_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it `ans(1)` is 1.
! @endnote
!
! Returns:
!   ans : REAL(DFP)(SIZE(xij, 2)) - coefficients
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_2.F90)
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_3.F90)
!   prism and pyramid
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff1_]], [[LagrangeCoeff2]],
! [[LagrangeVandermonde]]

INTERFACE LagrangeCoeff
  MODULE FUNCTION LagrangeCoeff1(order, elemType, i, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: i
    !! Index of the Lagrange polynomial, from 1 to `SIZE(xij, 2)`.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of rows is the spatial dimension.
    REAL(DFP) :: ans(SIZE(xij, 2))
    !! Coefficients of the polynomial.
  END FUNCTION LagrangeCoeff1
END INTERFACE LagrangeCoeff

!----------------------------------------------------------------------------
!                                                           LagrangeCoeff_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes the monomial coefficients of one Lagrange polynomial.
!
! Writes the coefficients of the `i`-th Lagrange polynomial into `ans`.
! The coefficients refer to the monomial basis.
! The polynomial equals 1 at the `i`-th point of `xij` and 0 at the other
! points.
!
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `tsize`.
! It changes only `ans(1:tsize)`. Other entries stay unchanged.
!
! The result `c` solves `V c = e`.
! Here `V` is the Vandermonde matrix at the points `xij`.
! The vector `e` has a 1 at position `i` and 0 elsewhere.
!
! This routine is the `i` form of the generic interface `LagrangeCoeff_`.
!
! @note
! For a pyramid, the coefficients refer to the orthogonal basis of the
! biunit pyramid, not to monomials. See [[OrthogonalBasis_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it `tsize` is 1 and `ans(1)` is 1.
! @endnote
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff__test_2.F90)
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_3.F90)
!   prism and pyramid
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff1]], [[LagrangeCoeff2_]],
! [[LagrangeVandermonde]]

INTERFACE LagrangeCoeff_
  MODULE SUBROUTINE LagrangeCoeff1_(order, elemType, i, xij, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: i
    !! Index of the Lagrange polynomial, from 1 to `SIZE(xij, 2)`.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of rows is the spatial dimension.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients of the polynomial.
    !! It needs at least `SIZE(xij, 2)` entries.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`.
  END SUBROUTINE LagrangeCoeff1_
END INTERFACE LagrangeCoeff_

!----------------------------------------------------------------------------
!                                                           LagrangeCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the monomial coefficients of all Lagrange polynomials.
!
! Returns a square matrix `C`.
! Column `j` of `C` holds the coefficients of the `j`-th Lagrange
! polynomial in the monomial basis.
! That polynomial equals 1 at the `j`-th point of `xij` and 0 at the other
! points.
!
! The matrix solves `V C = I`.
! Here `V` is the Vandermonde matrix at the points `xij`.
! Hence `C` is the inverse of `V`.
!
! This routine is the form without `i` of the generic interface
! `LagrangeCoeff`.
!
! @note
! For a pyramid, the coefficients refer to the orthogonal basis of the
! biunit pyramid, not to monomials. See [[OrthogonalBasis_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it `ans(1, 1)` is 1.
! @endnote
!
! Returns:
!   ans : REAL(DFP)(SIZE(xij, 2), SIZE(xij, 2)) - coefficients
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_2.F90)
!   for several element types
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_3.F90)
!   prism and pyramid
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff2_]], [[LagrangeCoeff1]],
! [[LagrangeVandermonde]]

INTERFACE LagrangeCoeff
  MODULE FUNCTION LagrangeCoeff2(order, elemType, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of rows is the spatial dimension.
    REAL(DFP) :: ans(SIZE(xij, 2), SIZE(xij, 2))
    !! Coefficients. Column `j` belongs to the `j`-th polynomial.
  END FUNCTION LagrangeCoeff2
END INTERFACE LagrangeCoeff

!----------------------------------------------------------------------------
!                                                           LagrangeCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes the monomial coefficients of all Lagrange polynomials.
!
! Writes a square matrix `C` into `ans`.
! Column `j` of `C` holds the coefficients of the `j`-th Lagrange
! polynomial in the monomial basis.
! That polynomial equals 1 at the `j`-th point of `xij` and 0 at the other
! points.
!
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `nrow` and `ncol`.
! The routine changes only `ans(1:nrow, 1:ncol)`. Other entries stay
! unchanged.
!
! The matrix solves `V C = I`.
! Here `V` is the Vandermonde matrix at the points `xij`.
! Hence `C` is the inverse of `V`.
!
! This routine is the form without `i` of the generic interface
! `LagrangeCoeff_`.
!
! @note
! For a pyramid, the coefficients refer to the orthogonal basis of the
! biunit pyramid, not to monomials. See [[OrthogonalBasis_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it `nrow` and `ncol` are 1 and `ans(1, 1)` is 1.
! @endnote
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeCoeff__test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff__test_2.F90)
!   uses `LagrangeCoeff2_` on a triangle
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_3.F90)
!   prism and pyramid
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff2]], [[LagrangeCoeff1_]],
! [[LagrangeVandermonde_]]

INTERFACE LagrangeCoeff_
  MODULE SUBROUTINE LagrangeCoeff2_(order, elemType, xij, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of rows is the spatial dimension.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Coefficients. Column `j` belongs to the `j`-th polynomial.
    !! It needs at least `SIZE(xij, 2)` rows and columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`.
  END SUBROUTINE LagrangeCoeff2_
END INTERFACE LagrangeCoeff_

!----------------------------------------------------------------------------
!                                                             LagrangeCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the monomial coefficients of one Lagrange polynomial,
!   given the Vandermonde matrix.
!
! Returns the coefficients of the `i`-th Lagrange polynomial.
! The coefficients refer to the monomial basis.
! The caller passes the Vandermonde matrix `v` instead of the points.
! This avoids building the matrix again for each polynomial.
!
! The result `c` solves `V c = e`.
! Here `V` is the matrix `v`.
! The vector `e` has a 1 at position `i` and 0 elsewhere.
!
! The routine factorizes a copy of `v` and leaves `v` unchanged.
!
! This routine is the `v` and `isVandermonde` form of the generic
! interface `LagrangeCoeff`.
!
! @note
! The value of `isVandermonde` is not used.
! The routine always treats `v` as a Vandermonde matrix.
! The argument only selects this form of `LagrangeCoeff`.
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it the routine sets `ans(1)` to 1 and ignores `v`.
! @endnote
!
! Returns:
!   ans : REAL(DFP)(SIZE(v, 1)) - coefficients
!
! Formula:
!   $$ V c = e_i $$
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_2.F90)
!   for several element types
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff3_]], [[LagrangeCoeff4]], [[LagrangeCoeff1]],
! [[LagrangeVandermonde]]

INTERFACE LagrangeCoeff
  MODULE FUNCTION LagrangeCoeff3(order, elemType, i, v, &
                                 isVandermonde) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    !! `SIZE(v, 1)` must equal `LagrangeDOF(order, elemType)`.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: i
    !! Index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`.
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix at the interpolation points.
    !! It is square with `SIZE(v, 1)` rows.
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! Only selects this form of `LagrangeCoeff`.
    !! Pass `.TRUE.`. The value is not used.
    REAL(DFP) :: ans(SIZE(v, 1))
    !! Coefficients of the polynomial.
  END FUNCTION LagrangeCoeff3
END INTERFACE LagrangeCoeff

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes the monomial coefficients of one Lagrange polynomial,
!   given the Vandermonde matrix.
!
! Writes the coefficients of the `i`-th Lagrange polynomial into `ans`.
! The coefficients refer to the monomial basis.
! The caller passes the Vandermonde matrix `v` instead of the points.
! This avoids building the matrix again for each polynomial.
!
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `tsize`.
! It changes only `ans(1:tsize)`. Other entries stay unchanged.
!
! The result `c` solves `V c = e`.
! Here `V` is the matrix `v`.
! The vector `e` has a 1 at position `i` and 0 elsewhere.
!
! The routine factorizes a copy of `v` and leaves `v` unchanged.
!
! This routine is the `v` and `isVandermonde` form of the generic
! interface `LagrangeCoeff_`.
!
! @note
! The value of `isVandermonde` is not used.
! The routine always treats `v` as a Vandermonde matrix.
! The argument only selects this form of `LagrangeCoeff_`.
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it the routine sets `tsize` to 1 and `ans(1)` to 1.
! It ignores `v`.
! @endnote
!
! Formula:
!   $$ V c = e_i $$
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff__test_2.F90)
!   uses `LagrangeCoeff3_` on a triangle
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff3]], [[LagrangeCoeff4_]], [[LagrangeCoeff1_]],
! [[LagrangeVandermonde]]

INTERFACE LagrangeCoeff_
  MODULE SUBROUTINE LagrangeCoeff3_(order, elemType, i, v, &
                                    isVandermonde, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    !! `SIZE(v, 1)` must equal `LagrangeDOF(order, elemType)`.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: i
    !! Index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`.
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix at the interpolation points.
    !! It is square with `SIZE(v, 1)` rows.
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! Only selects this form of `LagrangeCoeff_`.
    !! Pass `.TRUE.`. The value is not used.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients of the polynomial.
    !! It needs at least `SIZE(v, 1)` entries.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`.
  END SUBROUTINE LagrangeCoeff3_
END INTERFACE LagrangeCoeff_

!----------------------------------------------------------------------------
!                                                              LagrangeCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the monomial coefficients of one Lagrange polynomial,
!   given the LU factors of the Vandermonde matrix.
!
! Returns the coefficients of the `i`-th Lagrange polynomial.
! The coefficients refer to the monomial basis.
! The caller passes the LU factors of the Vandermonde matrix.
! The routine then only solves a triangular system.
! This is cheap when the caller needs several polynomials.
!
! The result `c` solves `V c = e`.
! Here `V` is the Vandermonde matrix.
! The vector `e` has a 1 at position `i` and 0 elsewhere.
!
! Compute `v` and `ipiv` once, with `GetLU` applied to the Vandermonde
! matrix.
! Then call this routine for each `i`.
!
! This routine is the `v` and `ipiv` form of the generic interface
! `LagrangeCoeff`.
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it the routine sets `ans(1)` to 1 and ignores `v` and `ipiv`.
! @endnote
!
! Returns:
!   ans : REAL(DFP)(SIZE(v, 1)) - coefficients
!
! Formula:
!   $$ V c = e_i $$
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_2.F90)
!   for several element types
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff4_]], [[LagrangeCoeff3]], [[LagrangeCoeff1]],
! [[LagrangeVandermonde]]

INTERFACE LagrangeCoeff
  MODULE FUNCTION LagrangeCoeff4(order, elemType, i, v, ipiv) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    !! `SIZE(v, 1)` must equal `LagrangeDOF(order, elemType)`.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: i
    !! Index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`.
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix, as returned by `GetLU`.
    !! It is square with `SIZE(v, 1)` rows.
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! Pivot indices of the LU factorization, as returned by `GetLU`.
    REAL(DFP) :: ans(SIZE(v, 1))
    !! Coefficients of the polynomial.
  END FUNCTION LagrangeCoeff4
END INTERFACE LagrangeCoeff

!----------------------------------------------------------------------------
!                                                              LagrangeCoeff
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes the monomial coefficients of one Lagrange polynomial,
!   given the LU factors of the Vandermonde matrix.
!
! Writes the coefficients of the `i`-th Lagrange polynomial into `ans`.
! The coefficients refer to the monomial basis.
! The caller passes the LU factors of the Vandermonde matrix.
! The routine then only solves a triangular system.
! This is cheap when the caller needs several polynomials.
!
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `tsize`.
! It changes only `ans(1:tsize)`. Other entries stay unchanged.
!
! The result `c` solves `V c = e`.
! Here `V` is the Vandermonde matrix.
! The vector `e` has a 1 at position `i` and 0 elsewhere.
!
! Compute `v` and `ipiv` once, with `GetLU` applied to the Vandermonde
! matrix.
! Then call this routine for each `i`.
!
! This routine is the `v` and `ipiv` form of the generic interface
! `LagrangeCoeff_`.
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it the routine sets `tsize` to 1 and `ans(1)` to 1.
! It ignores `v` and `ipiv`.
! @endnote
!
! Formula:
!   $$ V c = e_i $$
!
! Examples
!
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeCoeff__test_2.F90)
!   uses `LagrangeCoeff4_` on a quadrangle
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeCoeff_test_4.F90)
!   point, all forms
!
! See also: [[LagrangeCoeff4]], [[LagrangeCoeff3_]], [[LagrangeCoeff1_]],
! [[LagrangeVandermonde]]

INTERFACE LagrangeCoeff_
  MODULE SUBROUTINE LagrangeCoeff4_(order, elemType, i, v, ipiv, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    !! `SIZE(v, 1)` must equal `LagrangeDOF(order, elemType)`.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    INTEGER(I4B), INTENT(IN) :: i
    !! Index of the Lagrange polynomial, from 1 to `SIZE(v, 1)`.
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix, as returned by `GetLU`.
    !! It is square with `SIZE(v, 1)` rows.
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! Pivot indices of the LU factorization, as returned by `GetLU`.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! Coefficients of the polynomial.
    !! It needs at least `SIZE(v, 1)` entries.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! Number of entries written in `ans`.
  END SUBROUTINE LagrangeCoeff4_
END INTERFACE LagrangeCoeff_

!----------------------------------------------------------------------------
!                                                           LagrangeEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the values of all Lagrange polynomials at given points.
!
! Returns the values of all Lagrange polynomials of an element.
! The `j`-th polynomial equals 1 at the `j`-th interpolation point
! `xij(:, j)` and 0 at the other interpolation points.
! The value of the `j`-th polynomial at the point `x(:, i)` is `ans(i, j)`.
!
! The routine builds the polynomial coefficients from `xij`.
! To skip this work in later calls, pass `coeff` and use `firstCall`.
!
! 1. In the first call, set `firstCall` to `.TRUE.`.
!    The routine stores the coefficients in `coeff`.
! 2. In later calls, set `firstCall` to `.FALSE.`.
!    The routine reuses the coefficients in `coeff`.
!
! Reuse `coeff` only with the same `xij`, `order`, `elemType` and
! `basisType`.
!
! @note
! Set `firstCall` to `.FALSE.` only when `coeff` is present.
! Without `coeff`, the routine builds the coefficients in every call.
! @endnote
!
! @note
! For a pyramid, the routine uses the orthogonal basis.
! See [[LagrangeEvalAll_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it every value in `ans` is 1.
! @endnote
!
! Returns:
!   ans : REAL(DFP)(SIZE(x, 2), SIZE(xij, 2)) - values
!
! Formula:
!   $$ \ell_j(x_i) = \delta_{ij}, \quad \sum_j \ell_j(x) = 1 $$
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeEvalAll_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeEvalAll_test_2.F90)
!   several element types, reuse of `coeff`, and `basisType`
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeEvalAll_test_3.F90)
!   prism and pyramid
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeEvalAll_test_4.F90)
!   point
!
! See also: [[LagrangeEvalAll1_]], [[LagrangeGradientEvalAll1]],
! [[LagrangeCoeff]]

INTERFACE LagrangeEvalAll
  MODULE FUNCTION LagrangeEvalAll1(order, elemType, x, xij, domainName, &
                 coeff, firstCall, basisType, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Evaluation points, one per column.
    !! `x(1, :)` holds the x coordinates, `x(2, :)` the y coordinates,
    !! and `x(3, :)` the z coordinates.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of columns is `LagrangeDOF(order, elemType)`.
    !! The argument has `INTENT(INOUT)`, so pass a variable.
    CHARACTER(*), INTENT(IN) :: domainName
    !! Reference domain, `"UNIT"` or `"BIUNIT"`.
    !! Triangle, tetrahedron, prism and pyramid use it.
    !! Other elements ignore it.
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
    !! Coefficients of the Lagrange polynomials.
    !! It needs at least `SIZE(xij, 2)` rows and columns.
    !! The routine uses the leading `SIZE(xij, 2)` square block.
    !! The routine writes it when `firstCall` is true.
    !! It reads it otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine builds `coeff`.
    !! If false, the routine uses `coeff` as it is.
    !! Default: `.TRUE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Polynomial family used to build the basis.
    !! Default: `TypePolynomialOpt%Monomial`.
    !! Other values include `TypePolynomialOpt%Legendre`
    !! and `TypePolynomialOpt%Jacobi`.
    !! The supported values depend on the element.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Parameters of the Jacobi and ultraspherical families.
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2))
    !! Values of the Lagrange polynomials.
    !! `ans(i, j)` is the `j`-th polynomial at the point `x(:, i)`.
  END FUNCTION LagrangeEvalAll1
END INTERFACE LagrangeEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes the values of all Lagrange polynomials at given points.
!
! Writes the values of all Lagrange polynomials of an element into `ans`.
! The `j`-th polynomial equals 1 at the `j`-th interpolation point
! `xij(:, j)` and 0 at the other interpolation points.
! The value of the `j`-th polynomial at the point `x(:, i)` is `ans(i, j)`.
!
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `nrow` and `ncol`.
! It changes only `ans(1:nrow, 1:ncol)`. Other entries stay unchanged.
!
! The routine builds the polynomial coefficients from `xij`.
! To skip this work in later calls, pass `coeff` and use `firstCall`.
!
! 1. In the first call, set `firstCall` to `.TRUE.`.
!    The routine stores the coefficients in `coeff`.
! 2. In later calls, set `firstCall` to `.FALSE.`.
!    The routine reuses the coefficients in `coeff`.
!
! Reuse `coeff` only with the same `xij`, `order`, `elemType` and
! `basisType`.
!
! @note
! Set `firstCall` to `.FALSE.` only when `coeff` is present.
! Without `coeff`, the routine builds the coefficients in every call.
! @endnote
!
! @note
! For a pyramid, the routine uses the orthogonal basis.
! See [[LagrangeEvalAll_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it `nrow` is `SIZE(x, 2)`, `ncol` is 1, and `ans(1:nrow, 1)` is 1.
! If `coeff` is present and the routine builds it, `coeff(1, 1)` is 1.
! @endnote
!
! Formula:
!   $$ \ell_j(x_i) = \delta_{ij}, \quad \sum_j \ell_j(x) = 1 $$
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeEvalAll__test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll__test_2.F90)
!   builds a `coeff` array larger than needed
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeEvalAll_test_4.F90)
!   point
!
! See also: [[LagrangeEvalAll1]], [[LagrangeGradientEvalAll1_]],
! [[LagrangeCoeff_]]

INTERFACE LagrangeEvalAll_
  MODULE SUBROUTINE LagrangeEvalAll1_(order, elemType, x, xij, ans, &
     nrow, ncol, domainName, coeff, firstCall, basisType, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Evaluation points, one per column.
    !! `x(1, :)` holds the x coordinates, `x(2, :)` the y coordinates,
    !! and `x(3, :)` the z coordinates.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of columns is `LagrangeDOF(order, elemType)`.
    !! The argument has `INTENT(INOUT)`, so pass a variable.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! Values of the Lagrange polynomials.
    !! `ans(i, j)` is the `j`-th polynomial at the point `x(:, i)`.
    !! It needs at least `SIZE(x, 2)` rows and `SIZE(xij, 2)` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! Number of rows and columns written in `ans`.
    !! `nrow` is `SIZE(x, 2)` and `ncol` is `SIZE(xij, 2)`.
    CHARACTER(*), INTENT(IN) :: domainName
    !! Reference domain, `"UNIT"` or `"BIUNIT"`.
    !! Triangle, tetrahedron, prism and pyramid use it.
    !! Other elements ignore it.
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
    !! Coefficients of the Lagrange polynomials.
    !! It needs at least `SIZE(xij, 2)` rows and columns.
    !! The routine uses the leading `SIZE(xij, 2)` square block.
    !! The routine writes it when `firstCall` is true.
    !! It reads it otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine builds `coeff`.
    !! If false, the routine uses `coeff` as it is.
    !! Default: `.TRUE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Polynomial family used to build the basis.
    !! Default: `TypePolynomialOpt%Monomial`.
    !! Other values include `TypePolynomialOpt%Legendre`
    !! and `TypePolynomialOpt%Jacobi`.
    !! The supported values depend on the element.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Parameters of the Jacobi and ultraspherical families.
  END SUBROUTINE LagrangeEvalAll1_
END INTERFACE LagrangeEvalAll_

!----------------------------------------------------------------------------
!                                                           LagrangeEvalAll
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Returns the gradients of all Lagrange polynomials at given points.
!
! Returns the gradients of all Lagrange polynomials of an element.
! The `j`-th polynomial equals 1 at the `j`-th interpolation point
! `xij(:, j)` and 0 at the other interpolation points.
! The derivative of the `j`-th polynomial with respect to the `k`-th
! coordinate at the point `x(:, i)` is `ans(i, j, k)`.
!
! The routine builds the polynomial coefficients from `xij`.
! To skip this work in later calls, pass `coeff` and use `firstCall`.
!
! 1. In the first call, set `firstCall` to `.TRUE.`.
!    The routine stores the coefficients in `coeff`.
! 2. In later calls, set `firstCall` to `.FALSE.`.
!    The routine reuses the coefficients in `coeff`.
!
! Reuse `coeff` only with the same `xij`, `order`, `elemType` and
! `basisType`.
!
! @note
! Set `firstCall` to `.FALSE.` only when `coeff` is present.
! Without `coeff`, the routine builds the coefficients in every call.
! @endnote
!
! @note
! For a pyramid, the routine uses the orthogonal basis.
! See [[LagrangeGradientEvalAll_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it every gradient in `ans` is 0.
! @endnote
!
! Returns:
!   ans : REAL(DFP)(SIZE(x, 2), SIZE(xij, 2), SIZE(x, 1)) - gradients
!
! Formula:
!   $$ \nabla \ell_j(x) = \sum_k C_{kj} \nabla m_k(x) $$
!
! Here `C` holds the coefficients and `m_k` are the basis functions.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll_test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll_test_2.F90)
!   several element types, reuse of `coeff`, and `basisType`
! - [test 3](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll_test_3.F90)
!   prism and pyramid
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll_test_4.F90)
!   point
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll__test_2.F90)
!   of `LagrangeGradientEvalAll_`, reuse of a larger `coeff` array
!
! See also: [[LagrangeGradientEvalAll1_]], [[LagrangeEvalAll1]],
! [[LagrangeCoeff]]

INTERFACE LagrangeGradientEvalAll
  MODULE FUNCTION LagrangeGradientEvalAll1(order, elemType, x, xij, &
     domainName, coeff, firstCall, basisType, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Evaluation points, one per column.
    !! `x(1, :)` holds the x coordinates, `x(2, :)` the y coordinates,
    !! and `x(3, :)` the z coordinates.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of columns is `LagrangeDOF(order, elemType)`.
    !! The argument has `INTENT(INOUT)`, so pass a variable.
    CHARACTER(*), INTENT(IN) :: domainName
    !! Reference domain, `"UNIT"` or `"BIUNIT"`.
    !! Triangle, tetrahedron, prism and pyramid use it.
    !! Other elements ignore it.
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
    !! Coefficients of the Lagrange polynomials.
    !! It needs at least `SIZE(xij, 2)` rows and columns.
    !! The routine uses the leading `SIZE(xij, 2)` square block.
    !! The routine writes it when `firstCall` is true.
    !! It reads it otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine builds `coeff`.
    !! If false, the routine uses `coeff` as it is.
    !! Default: `.TRUE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Polynomial family used to build the basis.
    !! Default: `TypePolynomialOpt%Monomial`.
    !! Other values include `TypePolynomialOpt%Legendre`
    !! and `TypePolynomialOpt%Jacobi`.
    !! The supported values depend on the element.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Parameters of the Jacobi and ultraspherical families.
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2), SIZE(x, 1))
    !! Gradients of the Lagrange polynomials.
    !! `ans(i, j, k)` is the derivative of the `j`-th polynomial
    !! with respect to the `k`-th coordinate at the point `x(:, i)`.
  END FUNCTION LagrangeGradientEvalAll1
END INTERFACE LagrangeGradientEvalAll

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-10-30
! summary: Writes the gradients of all Lagrange polynomials at given points.
!
! Writes the gradients of all Lagrange polynomials of an element into
! `ans`.
! The `j`-th polynomial equals 1 at the `j`-th interpolation point
! `xij(:, j)` and 0 at the other interpolation points.
! The derivative of the `j`-th polynomial with respect to the `k`-th
! coordinate at the point `x(:, i)` is `ans(i, j, k)`.
!
! It does not allocate `ans`. The caller supplies an array that is large
! enough.
! The routine sets `dim1`, `dim2` and `dim3`.
! It changes only `ans(1:dim1, 1:dim2, 1:dim3)`. Other entries stay
! unchanged.
!
! The routine builds the polynomial coefficients from `xij`.
! To skip this work in later calls, pass `coeff` and use `firstCall`.
!
! 1. In the first call, set `firstCall` to `.TRUE.`.
!    The routine stores the coefficients in `coeff`.
! 2. In later calls, set `firstCall` to `.FALSE.`.
!    The routine reuses the coefficients in `coeff`.
!
! Reuse `coeff` only with the same `xij`, `order`, `elemType` and
! `basisType`.
!
! @note
! Set `firstCall` to `.FALSE.` only when `coeff` is present.
! Without `coeff`, the routine builds the coefficients in every call.
! @endnote
!
! @note
! For a pyramid, the routine uses the orthogonal basis.
! See [[LagrangeGradientEvalAll_Pyramid]].
! @endnote
!
! @note
! A `Point` element has one basis function, the constant 1.
! For it `dim2` is 1 and `ans(1:dim1, 1, 1:dim3)` is 0.
! If `coeff` is present and the routine builds it, `coeff(1, 1)` is 1.
! @endnote
!
! Formula:
!   $$ \nabla \ell_j(x) = \sum_k C_{kj} \nabla m_k(x) $$
!
! Here `C` holds the coefficients and `m_k` are the basis functions.
!
! Examples
!
! - [test 1](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll__test_1.F90)
! - [test 2](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll__test_2.F90)
!   reuse of a `coeff` array larger than needed
! - [test 4](|base|LagrangePolynomialUtility/examples/LagrangeGradientEvalAll_test_4.F90)
!   point
!
! See also: [[LagrangeGradientEvalAll1]], [[LagrangeEvalAll1_]],
! [[LagrangeCoeff_]]

INTERFACE LagrangeGradientEvalAll_
  MODULE SUBROUTINE LagrangeGradientEvalAll1_(order, elemType, x, xij, ans, &
           dim1, dim2, dim3, domainName, coeff, firstCall, basisType, alpha, &
                                              beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! Polynomial order, a nonnegative integer.
    INTEGER(I4B), INTENT(IN) :: elemType
    !! Element type, for example `Line` or `Triangle`.
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Evaluation points, one per column.
    !! `x(1, :)` holds the x coordinates, `x(2, :)` the y coordinates,
    !! and `x(3, :)` the z coordinates.
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points, one per column.
    !! The number of columns is `LagrangeDOF(order, elemType)`.
    !! The argument has `INTENT(INOUT)`, so pass a variable.
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! Gradients of the Lagrange polynomials.
    !! `ans(i, j, k)` is the derivative of the `j`-th polynomial
    !! with respect to the `k`-th coordinate at the point `x(:, i)`.
    !! It needs at least `SIZE(x, 2)` by `SIZE(xij, 2)` by `SIZE(x, 1)`
    !! entries.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! Extents written in `ans`.
    !! `dim1` is `SIZE(x, 2)`, `dim2` is `SIZE(xij, 2)`,
    !! and `dim3` is `SIZE(x, 1)`.
    CHARACTER(*), INTENT(IN) :: domainName
    !! Reference domain, `"UNIT"` or `"BIUNIT"`.
    !! Triangle, tetrahedron, prism and pyramid use it.
    !! Other elements ignore it.
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
    !! Coefficients of the Lagrange polynomials.
    !! It needs at least `SIZE(xij, 2)` rows and columns.
    !! The routine uses the leading `SIZE(xij, 2)` square block.
    !! The routine writes it when `firstCall` is true.
    !! It reads it otherwise.
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If true, the routine builds `coeff`.
    !! If false, the routine uses `coeff` as it is.
    !! Default: `.TRUE.`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Polynomial family used to build the basis.
    !! Default: `TypePolynomialOpt%Monomial`.
    !! Other values include `TypePolynomialOpt%Legendre`
    !! and `TypePolynomialOpt%Jacobi`.
    !! The supported values depend on the element.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Parameters of the Jacobi and ultraspherical families.
  END SUBROUTINE LagrangeGradientEvalAll1_
END INTERFACE LagrangeGradientEvalAll_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE LagrangePolynomialUtility
