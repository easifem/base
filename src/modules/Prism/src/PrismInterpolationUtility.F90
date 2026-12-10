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
PUBLIC :: QuadraturePoint_Prism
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
! @warning
! This function is not implemented yet.
! It prints an error message to `stderr`.
! It returns an empty string.
! @endwarning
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
    !! reference element domain; empty for now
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
! @warning
! This function is not implemented yet.
! It prints no message.
! It returns an array with 3 rows and no columns.
! @endwarning
!
! Examples
!
! - [test 1](|base|Prism/examples/EquidistanceInPoint_Prism_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION EquidistanceInPoint_Prism(order, xij) &
    & RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
  !! order
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
  !! coordinates of point 1 and point 2 in $x_{iJ}$ format
  !! number of rows = nsd
  !! number of cols = 4
    REAL(DFP), ALLOCATABLE :: ans(:, :)
  !! returned coordinates in $x_{iJ}$ format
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
! The node numbering follows the Gmsh convention.
!
! @warning
! This function is not fully implemented yet (issue 160).
! It allocates `ans` with 3 rows and `LagrangeDOF_Prism(order)` columns.
! It does not fill in the coordinates.
! @endwarning

INTERFACE
  MODULE PURE FUNCTION EquidistancePoint_Prism(order, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of point 1 and point 2 in $x_{iJ}$ format
    !! number of rows = nsd
    !! number of cols = 3
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! returned coordinates in $x_{iJ}$ format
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
! The routine sets `nrow` to 3 and `ncol` to `LagrangeDOF_Prism(order)`.
! The routine does not allocate memory.
!
! @warning
! This routine is not fully implemented yet (issue 160).
! It sets `nrow` and `ncol` only.
! It does not write the coordinates into `ans`.
! @endwarning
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
    !! coordinates of the vertices in $x_{iJ}$ format, not used
  END SUBROUTINE EquidistancePoint_Prism_
END INTERFACE

!----------------------------------------------------------------------------
!                                            InterpolationPoint_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the interpolation points on a prism.
!
! The function supports only `ipType = Equidistance`.
! In that case it returns the result of
! [[EquidistancePoint_Prism]].
! For every other type, the function prints an error message to `stderr`.
! Then `nodecoord` has 3 rows and no columns.
!
! @warning
! The equidistant points are not filled in yet (issue 160).
! @endwarning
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
    !! layout of the points, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the vertices in $x_{iJ}$ format
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha, beta, lambda
    !! Jacobi and Ultraspherical parameters, not used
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
! @warning
! This routine is not implemented yet.
! It prints an error message to `stderr`.
! It sets `nrow` and `ncol` to 0 and does not change `ans`.
! @endwarning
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
    !! layout of the points, not used
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the vertices in $x_{iJ}$ format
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
! @note
! The routine ignores `basisType`, `refPrism`, `alpha`, `beta` and
! `lambda`.
! @endnote
!
! @note
! `xij` must have `LagrangeDOF_Prism(order)` columns.
! @endnote
!
! Examples
!
! - [test 2](|base|Prism/examples/LagrangeCoeff_Prism_test_2.F90)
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
    !! basis type: monomials, Jacobi (Dubiner) or hierarchical
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical polynomial parameter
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
! @note
! The routine ignores `basisType`, `refPrism`, `alpha`, `beta` and
! `lambda`.
! @endnote
!
! @note
! `xij` must have `LagrangeDOF_Prism(order)` columns.
! @endnote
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
    !! basis type: monomials, Jacobi (Dubiner) or hierarchical
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` (default) or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical polynomial parameter
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coefficients, one column per Lagrange polynomial.
    !! The size should be at least `SIZE(xij, 2)` by `SIZE(xij, 2)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE LagrangeCoeff_Prism4_
END INTERFACE LagrangeCoeff_Prism_

!----------------------------------------------------------------------------
!                                                    QuadraturePoints_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns quadrature points on a prism from the order of the
! integrand.
!
! The points should integrate a polynomial of degree `order` exactly.
!
! @note
! This function is not implemented yet.
! It prints an error message to `stderr`.
! The result has 4 rows and no columns.
! @endnote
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
    !! quadrature point type, currently not used
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points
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
! The argument `nips` gives the number of quadrature points.
! The intended design uses economical rules for up to 79 points.
!
! @note
! This function is not implemented yet.
! It prints an error message to `stderr`.
! The result has 4 rows and no columns.
! @endnote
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
    !! number of quadrature points in `nips(1)`.
    !! The intended limit is 79 points.
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type, currently not used
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points
  END FUNCTION QuadraturePoint_Prism2
END INTERFACE QuadraturePoint_Prism

!----------------------------------------------------------------------------
!                                               TensorQuadraturePoints_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-20
! summary: Returns tensor-product quadrature points on a prism from the
! order of the integrand.
!
! The rule is a tensor product of one-dimensional rules.
!
! @note
! This function is not implemented yet.
! It prints an error message to `stderr`.
! The result has 4 rows and no columns.
! @endnote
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
    !! quadrature point type, currently not used
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points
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
! The number of points in the x, y and z directions are `nipsx`, `nipsy`
! and `nipsz`.
!
! @note
! This function is not implemented yet.
! It prints an error message to `stderr`.
! The result has 4 rows and no columns.
! @endnote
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
    !! quadrature point type, currently not used
    CHARACTER(*), INTENT(IN) :: refPrism
    !! reference prism, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! nodal coordinates of the prism.
    !! It has 3 rows and 6 columns, one column per vertex.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points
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
! @note
! The computation is not implemented yet.
! The function prints an error message to `stderr` and returns zeros.
! @endnote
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
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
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
! @note
! The computation is not implemented yet.
! The routine prints an error message to `stderr`.
! It sets `tsize` to 0 and does not change `ans`.
! @endnote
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
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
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
! @note
! The computation is not implemented yet.
! The function prints an error message to `stderr` and returns zeros.
! @endnote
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
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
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
! @note
! The computation is not implemented yet.
! The routine prints an error message to `stderr`.
! It sets `nrow` and `ncol` to 0 and does not change `ans`.
! @endnote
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
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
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
! every point in `x`.
!
! @note
! The computation is not implemented yet.
! The function prints an error message to `stderr` and returns zeros.
! @endnote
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
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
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
! This routine should write the gradient of every Lagrange
! polynomial at every point of `x` into the preallocated array `ans`.
! It should also return the extents used in `dim1`, `dim2` and `dim3`.
!
! @note
! The computation is not implemented yet.
! The routine prints an error message to `stderr`.
! It sets `dim1`, `dim2` and `dim3` to 0 and does not change `ans`.
! @endnote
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
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
  END SUBROUTINE LagrangeGradientEvalAll_Prism1_
END INTERFACE LagrangeGradientEvalAll_Prism_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE PrismInterpolationUtility
