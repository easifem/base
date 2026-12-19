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

MODULE HexahedronInterpolationUtility
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE String_Class, ONLY: String
IMPLICIT NONE
PRIVATE

PUBLIC :: LagrangeDegree_Hexahedron
PUBLIC :: LagrangeDOF_Hexahedron
PUBLIC :: LagrangeInDOF_Hexahedron
PUBLIC :: EquidistancePoint_Hexahedron
PUBLIC :: EquidistancePoint_Hexahedron_
PUBLIC :: EquidistanceInPoint_Hexahedron
PUBLIC :: InterpolationPoint_Hexahedron
PUBLIC :: InterpolationPoint_Hexahedron_
PUBLIC :: IJK2VEFC_Hexahedron
PUBLIC :: LagrangeCoeff_Hexahedron
PUBLIC :: LagrangeCoeff_Hexahedron_
PUBLIC :: EdgeConnectivity_Hexahedron
PUBLIC :: FacetConnectivity_Hexahedron
PUBLIC :: TensorProdBasis_Hexahedron
PUBLIC :: TensorProdBasis_Hexahedron_
PUBLIC :: OrthogonalBasis_Hexahedron
PUBLIC :: OrthogonalBasis_Hexahedron_
PUBLIC :: VertexBasis_Hexahedron
PUBLIC :: xEdgeBasis_Hexahedron
PUBLIC :: yEdgeBasis_Hexahedron
PUBLIC :: zEdgeBasis_Hexahedron
PUBLIC :: EdgeBasis_Hexahedron
PUBLIC :: xyFacetBasis_Hexahedron
PUBLIC :: yzFacetBasis_Hexahedron
PUBLIC :: xzFacetBasis_Hexahedron
PUBLIC :: FacetBasis_Hexahedron
PUBLIC :: CellBasis_Hexahedron
PUBLIC :: HeirarchicalBasis_Hexahedron
PUBLIC :: HeirarchicalBasis_Hexahedron_
PUBLIC :: QuadratureNumber_Hexahedron
PUBLIC :: QuadraturePoint_Hexahedron
PUBLIC :: QuadraturePoint_Hexahedron_
PUBLIC :: LagrangeEvalAll_Hexahedron
PUBLIC :: LagrangeEvalAll_Hexahedron_
PUBLIC :: GetVertexDOF_Hexahedron
PUBLIC :: GetEdgeDOF_Hexahedron
PUBLIC :: GetFacetDOF_Hexahedron
PUBLIC :: GetCellDOF_Hexahedron
PUBLIC :: RefElemDomain_Hexahedron
PUBLIC :: LagrangeGradientEvalAll_Hexahedron
PUBLIC :: LagrangeGradientEvalAll_Hexahedron_
PUBLIC :: OrthogonalBasisGradient_Hexahedron
PUBLIC :: OrthogonalBasisGradient_Hexahedron_
PUBLIC :: TensorProdBasisGradient_Hexahedron
PUBLIC :: TensorProdBasisGradient_Hexahedron_
PUBLIC :: HeirarchicalBasisGradient_Hexahedron
PUBLIC :: HeirarchicalBasisGradient_Hexahedron_
PUBLIC :: GetTotalDOF_Hexahedron
PUBLIC :: GetTotalInDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                      GetTotalDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the total number of degrees of freedom of a
! Lagrange polynomial on a hexahedron.
!
! The function returns `(order + 1)**3`.
! This count includes vertex, edge, facet and cell degrees of freedom.
!
! @note
! `baseContinuity` and `baseInterpolation` are not used.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetTotalDOF_Hexahedron_test_1.F90)
!
! See also: [[GetTotalInDOF_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION GetTotalDOF_Hexahedron(order, baseContinuity, &
                                              baseInterpolation) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis function family, not used
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION GetTotalDOF_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                  LagrangeInDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of degrees of freedom strictly inside a
! hexahedron, for one order in all directions.
!
! The function returns `(order - 1)**3`.
! It returns 0 for order 0.
! These degrees of freedom do not lie on a vertex, an edge or a facet.
!
! @note
! `baseContinuity` and `baseInterpolation` are not used.
! @endnote
!
! Changes:
!   - 2026-12-10: Returns 0 for order 0. Before, it returned -1.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetTotalInDOF_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/GetTotalInDOF_Hexahedron_test_2.F90)
!   with order 0
!
! See also: [[GetTotalDOF_Hexahedron]]

INTERFACE GetTotalInDOF_Hexahedron
  MODULE PURE FUNCTION GetTotalInDOF_Hexahedron1(order, baseContinuity, &
                                                 baseInterpolation) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in all directions
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis function family, not used
    INTEGER(I4B) :: ans
    !! number of interior degrees of freedom
  END FUNCTION GetTotalInDOF_Hexahedron1
END INTERFACE GetTotalInDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                  GetTotalInDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of degrees of freedom strictly inside a
! hexahedron, for a separate order in each direction.
!
! The function returns `(p - 1) * (q - 1) * (r - 1)`.
! It returns 0 if an order is 0.
! These degrees of freedom do not lie on a vertex, an edge or a facet.
!
! @note
! `baseContinuity` and `baseInterpolation` are not used.
! @endnote
!
! Changes:
!   - 2026-12-10: Returns 0 if an order is 0.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetTotalInDOF_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/GetTotalInDOF_Hexahedron_test_2.F90)
!   with order 0
!
! See also: [[GetTotalDOF_Hexahedron]]

INTERFACE GetTotalInDOF_Hexahedron
  MODULE PURE FUNCTION GetTotalInDOF_Hexahedron2(p, q, r, baseContinuity, &
                                                 baseInterpolation) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! order in x, y and z direction
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis functions, not used
    CHARACTER(*), INTENT(IN) :: baseInterpolation
    !! basis function family, not used
    INTEGER(I4B) :: ans
    !! number of interior degrees of freedom
  END FUNCTION GetTotalInDOF_Hexahedron2
END INTERFACE GetTotalInDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                   RefElemDomain_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-03
! summary: Returns the name of the reference hexahedron domain.
!
! The function always returns the string `"BIUNIT"`.
! This is the biunit hexahedron, where each coordinate lies in `[-1, 1]`.
!
! @note
! `baseContinuity` and `baseInterpol` are not used.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/RefElemDomain_Hexahedron_test_1.F90)

INTERFACE
  MODULE FUNCTION RefElemDomain_Hexahedron(baseContinuity, baseInterpol) &
    RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! Cointinuity (conformity) of basis functions
    !! "H1", "HDiv", "HCurl", "DG"; not used
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! Basis function family for Interpolation
    !! Lagrange, Hierarchy, Serendipity, Hermit, Orthogonal; not used
    TYPE(String) :: ans
    !! name of the reference domain, `"BIUNIT"`
  END FUNCTION RefElemDomain_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                    GetVertexDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-24
! summary: Returns the number of vertex degrees of freedom of a
! hexahedron.
!
! The function always returns 8, one for each vertex.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetVertexDOF_Hexahedron_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION GetVertexDOF_Hexahedron() RESULT(ans)
    INTEGER(I4B) :: ans
    !! number of vertex degrees of freedom, always 8
  END FUNCTION GetVertexDOF_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                     GetEdgeDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-24
! summary: Returns the edge degrees of freedom on the four edges parallel
! to one axis.
!
! Each edge of order `pe` holds `pe - 1` degrees of freedom.
! The function sums this over the four edges and returns
! `MAX(pe1 + pe2 + pe3 + pe4 - 4, 0)`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetEdgeDOF_Hexahedron_test_1.F90)
!
! See also: [[GetEdgeDOF_Hexahedron4]]

INTERFACE GetEdgeDOF_Hexahedron
  MODULE PURE FUNCTION GetEdgeDOF_Hexahedron1(pe1, pe2, pe3, pe4) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1, pe2, pe3, pe4
    !! orders of the four edges parallel to one axis
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on these four edges
  END FUNCTION GetEdgeDOF_Hexahedron1
END INTERFACE GetEdgeDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetEdgeDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the edge degrees of freedom on all 12 edges, with one
! order per direction.
!
! All four edges parallel to the x axis have order `p`.
! The edges parallel to the y and z axes have orders `q` and `r`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetEdgeDOF_Hexahedron_test_1.F90)
!
! See also: [[GetEdgeDOF_Hexahedron1]]

INTERFACE GetEdgeDOF_Hexahedron
  MODULE PURE FUNCTION GetEdgeDOF_Hexahedron2(p, q, r) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! Order of approximation in x,y and z direction
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on all edges
  END FUNCTION GetEdgeDOF_Hexahedron2
END INTERFACE GetEdgeDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetEdgeDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the edge degrees of freedom on all 12 edges, with the
! same order on every edge.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetEdgeDOF_Hexahedron_test_1.F90)
!
! See also: [[GetEdgeDOF_Hexahedron2]]

INTERFACE GetEdgeDOF_Hexahedron
  MODULE PURE FUNCTION GetEdgeDOF_Hexahedron3(p) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! order on every edge
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on all edges
  END FUNCTION GetEdgeDOF_Hexahedron3
END INTERFACE GetEdgeDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetEdgeDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the edge degrees of freedom on all 12 edges, with one
! order per edge.
!
! The edges are in three groups of four, parallel to the x, y and z axes.
! The function adds the result of [[GetEdgeDOF_Hexahedron1]] for each
! group.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetEdgeDOF_Hexahedron_test_1.F90)
!
! See also: [[GetEdgeDOF_Hexahedron1]]

INTERFACE GetEdgeDOF_Hexahedron
  MODULE PURE FUNCTION GetEdgeDOF_Hexahedron4( &
    px1, px2, px3, px4, py1, py2, py3, py4, pz1, pz2, pz3, pz4) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: px1, px2, px3, px4
    !! orders alongs edges parallel to x axis
    INTEGER(I4B), INTENT(IN) :: py1, py2, py3, py4
    !! orders along edges parallel to y axis
    INTEGER(I4B), INTENT(IN) :: pz1, pz2, pz3, pz4
    !! orders along edges parallel to z axis
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on all edges
  END FUNCTION GetEdgeDOF_Hexahedron4
END INTERFACE GetEdgeDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetFacetDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the facet degrees of freedom on all six facets.
!
! The six facets form three pairs, parallel to the xy, xz and yz planes.
! Each pair has two orders, one per direction of the facet.
! A facet with orders `a` and `b` holds `(a - 1) * (b - 1)` degrees of
! freedom.
! The function counts both facets of each pair.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetFacetDOF_Hexahedron_test_1.F90)

INTERFACE GetFacetDOF_Hexahedron
  MODULE PURE FUNCTION GetFacetDOF_Hexahedron1( &
    pxy1, pxy2, pxz1, pxz2, pyz1, pyz2) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pxy1, pxy2
    !! orders in the two directions of the facets parallel to the xy plane
    INTEGER(I4B), INTENT(IN) :: pxz1, pxz2
    !! orders in the two directions of the facets parallel to the xz plane
    INTEGER(I4B), INTENT(IN) :: pyz1, pyz2
    !! orders in the two directions of the facets parallel to the yz plane
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on all facets
  END FUNCTION GetFacetDOF_Hexahedron1
END INTERFACE GetFacetDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetFacetDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the facet degrees of freedom on all six facets.
!
! The orders in the x, y and z directions are `p`, `q` and `r`.
! The facets parallel to the xy plane have orders `p` and `q`.
! The facets parallel to the xz plane have orders `p` and `r`.
! The facets parallel to the yz plane have orders `q` and `r`.
! A facet with orders `a` and `b` holds `(a - 1) * (b - 1)` degrees of
! freedom.
! The function counts both facets of each pair.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetFacetDOF_Hexahedron_test_1.F90)

INTERFACE GetFacetDOF_Hexahedron
  MODULE PURE FUNCTION GetFacetDOF_Hexahedron2(p, q, r) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! orders in x, y and z direction
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on all facets
  END FUNCTION GetFacetDOF_Hexahedron2
END INTERFACE GetFacetDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetFacetDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the degrees of freedom on a single facet.
!
! The facet has order `p` in one direction and `q` in the other.
! The result is `(p - 1) * (q - 1)`.
! It is 0 if an order is 0.
!
! Changes:
!   - 2026-12-10: Returns 0 if an order is 0.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetFacetDOF_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/GetFacetDOF_Hexahedron_test_2.F90)
!   with order 0

INTERFACE GetFacetDOF_Hexahedron
  MODULE PURE FUNCTION GetFacetDOF_Hexahedron3(p, q) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q
    !! orders in the two directions of the facet
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on the facet
  END FUNCTION GetFacetDOF_Hexahedron3
END INTERFACE GetFacetDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetFacetDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the facet degrees of freedom on all six facets for
! one order.
!
! Every facet has order `p` in both directions.
! The result is `6 * (p - 1)**2`.
! It is 0 if `p` is 0.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetFacetDOF_Hexahedron_test_1.F90)

INTERFACE GetFacetDOF_Hexahedron
  MODULE PURE FUNCTION GetFacetDOF_Hexahedron4(p) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! order in every direction of every facet
    INTEGER(I4B) :: ans
    !! number of degrees of freedom on all facets
  END FUNCTION GetFacetDOF_Hexahedron4
END INTERFACE GetFacetDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetFacetDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the degrees of freedom inside the cell.
!
! The orders in the x, y and z directions are `p`, `q` and `r`.
! The result is `(p - 1) * (q - 1) * (r - 1)`.
! It is 0 if an order is 0.
!
! Changes:
!   - 2026-12-10: Returns 0 if an order is 0.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetCellDOF_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/GetCellDOF_Hexahedron_test_2.F90)
!   with order 0

INTERFACE GetCellDOF_Hexahedron
  MODULE PURE FUNCTION GetCellDOF_Hexahedron1(p, q, r) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! orders in the x, y and z directions
    INTEGER(I4B) :: ans
    !! number of degrees of freedom inside the cell
  END FUNCTION GetCellDOF_Hexahedron1
END INTERFACE GetCellDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     GetFacetDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-24
! summary: Returns the degrees of freedom inside the cell for one order.
!
! The order is `p` in all three directions.
! The result is `(p - 1)**3`.
! It is 0 if `p` is 0.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetCellDOF_Hexahedron_test_1.F90)

INTERFACE GetCellDOF_Hexahedron
  MODULE PURE FUNCTION GetCellDOF_Hexahedron2(p) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! order in the x, y and z directions
    INTEGER(I4B) :: ans
    !! number of degrees of freedom inside the cell
  END FUNCTION GetCellDOF_Hexahedron2
END INTERFACE GetCellDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                 QuadratureNumber_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Returns the number of quadrature points in each direction.
!
! The rule is a tensor product of line rules.
! In each direction, the result is the point count of a line rule.
! That rule integrates a polynomial of the order of that direction
! exactly.
! The quadrature type can differ between directions.
!
! Returns:
!   ans : INTEGER(I4B) - number of points in the x, y and z directions
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadratureNumber_Hexahedron_test_1.F90)
!
! See also: [[QuadratureNumber_Line]]

INTERFACE
  MODULE PURE FUNCTION QuadratureNumber_Hexahedron( &
    p, q, r, quadType1, quadType2, quadType3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! orders of the polynomial in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2, quadType3
    !! quadrature types in the x, y and z directions
    INTEGER(I4B) :: ans(3)
    !! number of quadrature points in the x, y and z directions
  END FUNCTION QuadratureNumber_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                               FacetConnectivity_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-28
! summary: Returns the facet connectivity of the hexahedron.
!
! Column `j` of the result lists the four vertices of facet `j`.
! The facets are back, front, left, right, bottom and top, in this order.
! The vertex numbers run from 1 to 8.
!
! Every basis family uses the mesh order of
! [[GetFaceConnectivity_Hexahedron]]: (1,4,3,2), (5,6,7,8), (1,5,8,4),
! (2,3,7,6), (1,2,6,5), (3,4,8,7). Each facet starts at its smallest
! vertex and its normal points outward. So the facet orientation stored
! by the mesh applies to the hierarchical facet modes without remapping.
!
! @note
! `baseInterpol` and `baseContinuity` are not used. They are kept for
! compatibility.
! @endnote
!
! Changes:
!   - 2026-12-17: hierarchical and orthogonal bases use the mesh order
!     too (#1177)
!
! Returns:
!   ans : INTEGER(I4B) - vertex numbers, size 4 by 6
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetConnectivity_Hexahedron_test_1.F90)
!
! See also: [[EdgeConnectivity_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION FacetConnectivity_Hexahedron( &
    baseInterpol, baseContinuity) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! name of the basis, for example `"Lagrange"` or `"Hierarchy"`
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis; not used
    INTEGER(I4B) :: ans(4, 6)
    !! vertex numbers of each facet, one facet per column
  END FUNCTION FacetConnectivity_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                               EdgeConnectivity_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-07
! summary: Returns the edge connectivity of the hexahedron.
!
! Column `j` of the result lists the two vertices of edge `j`.
! The vertex numbers run from 1 to 8.
!
! @note
! `baseInterpol` and `baseContinuity` are not used.
! The result is the same for every basis.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - vertex numbers, size 2 by 12
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeConnectivity_Hexahedron_test_1.F90)
!
! See also: [[FacetConnectivity_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION EdgeConnectivity_Hexahedron( &
    baseInterpol, baseContinuity) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: baseInterpol
    !! name of the basis; not used
    CHARACTER(*), INTENT(IN) :: baseContinuity
    !! continuity of the basis; not used
    INTEGER(I4B) :: ans(2, 12)
    !! vertex numbers of each edge, one edge per column
  END FUNCTION EdgeConnectivity_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                  LagrangeDegree_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the monomial degrees of a Lagrange polynomial of one
! order.
!
! Each row holds the powers of `x`, `y` and `z` of one monomial.
! Each power runs from 0 to `order`.
! The `x` power changes fastest and the `z` power changes slowest.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable, size `(order + 1)**3` by 3
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeDegree_Hexahedron_test_1.F90)

INTERFACE LagrangeDegree_Hexahedron
  MODULE PURE FUNCTION LagrangeDegree_Hexahedron1(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order in every direction
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! monomial powers, one monomial per row
  END FUNCTION LagrangeDegree_Hexahedron1
END INTERFACE LagrangeDegree_Hexahedron

!----------------------------------------------------------------------------
!                                                  LagrangeDegree_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the monomial degrees of a Lagrange polynomial with
! one order per direction.
!
! Each row holds the powers of `x`, `y` and `z` of one monomial.
! The `x` power runs from 0 to `p`, the `y` power from 0 to `q` and the
! `z` power from 0 to `r`.
! The `x` power changes fastest and the `z` power changes slowest.
!
! Returns:
!   ans : INTEGER(I4B) - allocatable, `(p + 1) * (q + 1) * (r + 1)` rows
!   and 3 columns
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeDegree_Hexahedron_test_1.F90)

INTERFACE LagrangeDegree_Hexahedron
  MODULE PURE FUNCTION LagrangeDegree_Hexahedron2(p, q, r) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! order in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order in the z direction
    INTEGER(I4B), ALLOCATABLE :: ans(:, :)
    !! monomial powers, one monomial per row
  END FUNCTION LagrangeDegree_Hexahedron2
END INTERFACE LagrangeDegree_Hexahedron

!----------------------------------------------------------------------------
!                                                     LagrangeDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the total number of degrees of freedom of a Lagrange
! polynomial of one order on a hexahedron.
!
! The polynomial has the same order in the x, y and z directions.
! The count includes the nodes on the boundary and inside the cell.
!
! Formula:
!   $$ ans = (order + 1)^3 $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeDOF_Hexahedron_test_1.F90)
!
! See also: [[LagrangeInDOF_Hexahedron]]

INTERFACE LagrangeDOF_Hexahedron
  MODULE PURE FUNCTION LagrangeDOF_Hexahedron1(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order in every direction
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION LagrangeDOF_Hexahedron1
END INTERFACE LagrangeDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                     LagrangeDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the total number of degrees of freedom of a Lagrange
! polynomial with a separate order in each direction.
!
! The count includes the nodes on the boundary and inside the cell.
!
! Formula:
!   $$ ans = (p + 1)(q + 1)(r + 1) $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeDOF_Hexahedron_test_1.F90)
!
! See also: [[LagrangeInDOF_Hexahedron]]

INTERFACE LagrangeDOF_Hexahedron
  MODULE PURE FUNCTION LagrangeDOF_Hexahedron2(p, q, r) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! polynomial orders in the x, y and z directions
    INTEGER(I4B) :: ans
    !! total number of degrees of freedom
  END FUNCTION LagrangeDOF_Hexahedron2
END INTERFACE LagrangeDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                   LagrangeInDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of degrees of freedom strictly inside the
! hexahedron, for one order in every direction.
!
! Nodes on vertices, edges and facets are not counted.
!
! For order 0 the result is 0.
! The single node of this order does not count as an interior node.
!
! Changes:
!   - 2026-12-10: Returns 0 for order 0. Before, it returned -1.
!
! Formula:
!   $$ ans = \max(order - 1, 0)^3 $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeInDOF_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/LagrangeInDOF_Hexahedron_test_2.F90)
!   with order 0
!
! See also: [[LagrangeDOF_Hexahedron]]

INTERFACE LagrangeInDOF_Hexahedron
  MODULE PURE FUNCTION LagrangeInDOF_Hexahedron1(order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order in every direction
    INTEGER(I4B) :: ans
    !! number of degrees of freedom inside the cell
  END FUNCTION LagrangeInDOF_Hexahedron1
END INTERFACE LagrangeInDOF_Hexahedron

!----------------------------------------------------------------------------
!                                                   LagrangeInDOF_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the number of degrees of freedom strictly inside the
! hexahedron, with a separate order in each direction.
!
! Nodes on vertices, edges and facets are not counted.
! If an order is 0, the result is 0.
!
! Changes:
!   - 2026-12-10: Returns 0 if an order is 0.
!
! Formula:
!   $$ ans = \max(p - 1, 0) \max(q - 1, 0) \max(r - 1, 0) $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeInDOF_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/LagrangeInDOF_Hexahedron_test_2.F90)
!   with order 0
!
! See also: [[LagrangeDOF_Hexahedron]]

INTERFACE LagrangeInDOF_Hexahedron
  MODULE PURE FUNCTION LagrangeInDOF_Hexahedron2(p, q, r) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! polynomial orders in the x, y and z directions
    INTEGER(I4B) :: ans
    !! number of degrees of freedom inside the cell
  END FUNCTION LagrangeInDOF_Hexahedron2
END INTERFACE LagrangeInDOF_Hexahedron

!----------------------------------------------------------------------------
!                                           EquidistanceInPoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the equally spaced points strictly inside a hexahedron,
! for one order in every direction.
!
! The result leaves out the points on vertices, edges and facets.
! The points are the cell nodes of [[EquidistancePoint_Hexahedron]], in
! the same order.
!
! If `xij` is absent, the hexahedron is the biunit cube `[-1, 1]^3`.
! Otherwise, `xij` holds the eight vertices of the hexahedron.
!
! For `order` 0 and 1 the result has no columns.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EquidistanceInPoint_Hexahedron_test_1.F90)
!
! See also: [[EquidistancePoint_Hexahedron]]

INTERFACE EquidistanceInPoint_Hexahedron
  MODULE PURE FUNCTION EquidistanceInPoint_Hexahedron1(order, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order in every direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, size 3 by 8
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! coordinates of the interior points, one point per column,
    !! size 3 by `(order - 1)**3`
  END FUNCTION EquidistanceInPoint_Hexahedron1
END INTERFACE EquidistanceInPoint_Hexahedron

!----------------------------------------------------------------------------
!                                           EquidistanceInPoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-14
! summary: Returns the equally spaced points strictly inside a hexahedron,
! with a separate order in each direction.
!
! The result leaves out the points on vertices, edges and facets.
! The points are the cell nodes of [[EquidistancePoint_Hexahedron]], in
! the same order.
!
! If `xij` is absent, the hexahedron is the biunit cube `[-1, 1]^3`.
! Otherwise, `xij` holds the eight vertices of the hexahedron.
!
! If an order is 0 or 1, the result has no columns.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EquidistanceInPoint_Hexahedron_test_1.F90)
!
! See also: [[EquidistancePoint_Hexahedron]]

INTERFACE EquidistanceInPoint_Hexahedron
  MODULE PURE FUNCTION EquidistanceInPoint_Hexahedron2(p, q, r, xij) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! polynomial orders in the x, y and z directions
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, size 3 by 8
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! coordinates of the interior points, one point per column,
    !! size 3 by `(p - 1) * (q - 1) * (r - 1)`
  END FUNCTION EquidistanceInPoint_Hexahedron2
END INTERFACE EquidistanceInPoint_Hexahedron

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Returns the equally spaced nodes of a hexahedron, for one order
! in every direction.
!
! The nodes can serve to build Lagrange polynomials.
! Each column of the result holds one node, in the format $x_{iJ}$.
! The nodes follow the Gmsh numbering (VEFC): vertices first, then edges,
! facets and the cell interior.
!
! If `xij` is absent, the hexahedron is the biunit cube `[-1, 1]^3`.
! Otherwise, `xij` holds the eight vertices of the hexahedron.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EquidistancePoint_Hexahedron_test_1.F90)
!
! See also: [[EquidistancePoint_Hexahedron_]],
! [[EquidistanceInPoint_Hexahedron]]

INTERFACE EquidistancePoint_Hexahedron
  MODULE PURE FUNCTION EquidistancePoint_Hexahedron1(order, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order in every direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, size 3 by 8
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! coordinates of the nodes, one node per column,
    !! size 3 by `(order + 1)**3`
  END FUNCTION EquidistancePoint_Hexahedron1
END INTERFACE EquidistancePoint_Hexahedron

!----------------------------------------------------------------------------
!                                             EquidistancePoint_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Computes the equally spaced nodes of a hexahedron into an
! existing array, for one order in every direction.
!
! This is the version of [[EquidistancePoint_Hexahedron]] that does not
! allocate.
! The routine writes the nodes into `ans(1:nrow, 1:ncol)`.
! It does not change the rest of `ans`.
!
! @note
! `ans` must have at least 3 rows and `(order + 1)**3` columns.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EquidistancePoint_Hexahedron_test_1.F90)
!
! See also: [[EquidistancePoint_Hexahedron]]

INTERFACE EquidistancePoint_Hexahedron_
  MODULE PURE SUBROUTINE EquidistancePoint_Hexahedron1_(order, ans, nrow, &
                                                        ncol, xij)
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order in every direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, size 3 by 8
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coordinates of the nodes, one node per column
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows (always 3) and columns, `(order + 1)**3`, written
  END SUBROUTINE EquidistancePoint_Hexahedron1_
END INTERFACE EquidistancePoint_Hexahedron_

!----------------------------------------------------------------------------
!                                              EquidistancePoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Returns the equally spaced nodes of a hexahedron, with a
! separate order in each direction.
!
! The nodes can serve to build Lagrange polynomials.
! Each column of the result holds one node, in the format $x_{iJ}$.
! The nodes follow the Gmsh numbering (VEFC): vertices first, then edges,
! facets and the cell interior.
!
! If `xij` is absent, the hexahedron is the biunit cube `[-1, 1]^3`.
! Otherwise, `xij` holds the eight vertices of the hexahedron.
!
! A direction of order 0 has one point, at the centre of that direction.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EquidistancePoint_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/EquidistancePoint_Hexahedron_test_2.F90)
!   with order 0 in some directions
!
! See also: [[EquidistancePoint_Hexahedron_]],
! [[EquidistanceInPoint_Hexahedron]]

INTERFACE EquidistancePoint_Hexahedron
  MODULE PURE FUNCTION EquidistancePoint_Hexahedron2(p, q, r, xij) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! polynomial order in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! polynomial order in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! polynomial order in the z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, size 3 by 8
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! coordinates of the nodes, one node per column,
    !! size 3 by `(p + 1) * (q + 1) * (r + 1)`
  END FUNCTION EquidistancePoint_Hexahedron2
END INTERFACE EquidistancePoint_Hexahedron

!----------------------------------------------------------------------------
!                                             EquidistancePoint_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-12
! summary: Computes the equally spaced nodes of a hexahedron into an
! existing array, with a separate order in each direction.
!
! This is the version of [[EquidistancePoint_Hexahedron]] that does not
! allocate.
! The routine writes the nodes into `ans(1:nrow, 1:ncol)`.
! It does not change the rest of `ans`.
!
! @note
! `ans` must have at least 3 rows and `(p + 1) * (q + 1) * (r + 1)`
! columns.
! The routine does not check this.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EquidistancePoint_Hexahedron_test_1.F90)
!
! See also: [[EquidistancePoint_Hexahedron]]

INTERFACE EquidistancePoint_Hexahedron_
  MODULE PURE SUBROUTINE EquidistancePoint_Hexahedron2_(p, q, r, ans, nrow, &
                                                        ncol, xij)
    INTEGER(I4B), INTENT(IN) :: p
    !! polynomial order in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! polynomial order in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! polynomial order in the z direction
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coordinates of the nodes, one node per column
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows (always 3) and columns written;
    !! `ncol` is `(p + 1) * (q + 1) * (r + 1)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, size 3 by 8
  END SUBROUTINE EquidistancePoint_Hexahedron2_
END INTERFACE EquidistancePoint_Hexahedron_

!----------------------------------------------------------------------------
!                                            InterpolationPoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-08-18
! summary: Returns the interpolation points of a hexahedron, with one
!   order and one point type in all three directions.
!
! Returns the `(order+1)**3` interpolation points of a hexahedron.
! The order and the point type are the same in the x, y and z directions.
! The function allocates `ans`.
!
! The points are first built on the biunit hexahedron.
! If `xij` is present, the function maps them onto the hexahedron with
! the eight vertices in `xij`.
!
! The `layout` argument is not case sensitive.
! With `"VEFC"`, the function orders the points as vertices, edges,
! facets and then the cell interior.
! Any other value gives the `"INCREASING"` layout.
! In this layout x changes slowest and z changes fastest.
!
! Only the point types that need them use the Jacobi parameters `alpha`
! and `beta`, and the ultraspherical parameter `lambda`.
!
! Returns:
!   ans : REAL(DFP) - points, shape `(3, (order+1)**3)`
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/InterpolationPoint_Hexahedron_test_1.F90)
!
! See also: [[InterpolationPoint_Hexahedron2]]

INTERFACE InterpolationPoint_Hexahedron
  MODULE FUNCTION InterpolationPoint_Hexahedron1( &
    order, ipType, layout, xij, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type, used in all three directions,
    !! for example Equidistance, GaussLegendre, GaussLegendreLobatto,
    !! GaussChebyshev, GaussChebyshevLobatto, GaussJacobi or
    !! GaussJacobiLobatto
    CHARACTER(*), INTENT(IN) :: layout
    !! point ordering, `"VEFC"` or `"INCREASING"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the eight vertices of the hexahedron, shape `(3, 8)`.
    !! If absent, the points stay on the biunit hexahedron.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! interpolation points in xij format.
    !! Row 1, 2 and 3 hold the x, y and z coordinates.
    !! Each column is one point.
  END FUNCTION InterpolationPoint_Hexahedron1
END INTERFACE InterpolationPoint_Hexahedron

!----------------------------------------------------------------------------
!                                             InterpolationPoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-06-26
! summary: Computes the interpolation points of a hexahedron into an
!   existing array, with one order and one point type in all directions.
!
! Computes the same points as [[InterpolationPoint_Hexahedron1]], but
! writes them into the array `ans` instead of allocating a new one.
! The routine sets `nrow` and `ncol` to the part of `ans` it fills.
!
! Changes:
!   - 2026-12-10: Implemented. Before, it only printed an error message.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/InterpolationPoint_Hexahedron__test_1.F90)
!
! See also: [[InterpolationPoint_Hexahedron1]]

INTERFACE InterpolationPoint_Hexahedron_
  MODULE SUBROUTINE InterpolationPoint_Hexahedron1_( &
    order, ipType, ans, nrow, ncol, layout, xij, alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type, used in all three directions,
    !! for example Equidistance, GaussLegendre, GaussLegendreLobatto,
    !! GaussChebyshev, GaussChebyshevLobatto, GaussJacobi or
    !! GaussJacobiLobatto
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolation points in xij format.
    !! Row 1, 2 and 3 hold the x, y and z coordinates.
    !! Each column is one point.
    !! It needs at least 3 rows and `(order+1)**3` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `ans` that hold points
    CHARACTER(*), INTENT(IN) :: layout
    !! point ordering, `"VEFC"` or `"INCREASING"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the eight vertices of the hexahedron, shape `(3, 8)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! ultraspherical parameter
  END SUBROUTINE InterpolationPoint_Hexahedron1_
END INTERFACE InterpolationPoint_Hexahedron_

!----------------------------------------------------------------------------
!                                             InterpolationPoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-06-26
! summary: Returns the interpolation points of a hexahedron, with a
!   separate order and point type in each direction.
!
! Returns the `(p+1)*(q+1)*(r+1)` interpolation points of a hexahedron.
! The x, y and z directions have their own order and point type.
! The function allocates `ans`.
!
! The points are first built on the biunit hexahedron.
! If `xij` is present, the function maps them onto the hexahedron with
! the eight vertices in `xij`.
!
! The `layout` argument is not case sensitive.
! With `"VEFC"`, the function orders the points as vertices, edges,
! facets and then the cell interior.
! Any other value gives the `"INCREASING"` layout.
! In this layout x changes slowest and z changes fastest.
!
! The parameters `alpha`, `beta` and `lambda` with suffix 1, 2 or 3 belong
! to the x, y or z direction. A point type uses them only if it needs them.
!
! Returns:
!   ans : REAL(DFP) - points, shape `(3, (p+1)*(q+1)*(r+1))`
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/InterpolationPoint_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/InterpolationPoint_Hexahedron_test_2.F90)
!   with the `"INCREASING"` layout
!
! See also: [[InterpolationPoint_Hexahedron1]]

INTERFACE InterpolationPoint_Hexahedron
  MODULE FUNCTION InterpolationPoint_Hexahedron2( &
    p, q, r, ipType1, ipType2, ipType3, layout, xij, alpha1, beta1, lambda1, &
    alpha2, beta2, lambda2, alpha3, beta3, lambda3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! order in x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order in y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order in z direction
    INTEGER(I4B), INTENT(IN) :: ipType1
    !! interpolation point type in x direction
    INTEGER(I4B), INTENT(IN) :: ipType2
    !! interpolation point type in y direction
    INTEGER(I4B), INTENT(IN) :: ipType3
    !! interpolation point type in z direction
    CHARACTER(*), INTENT(IN) :: layout
    !! point ordering, `"VEFC"` or `"INCREASING"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the eight vertices of the hexahedron, shape `(3, 8)`.
    !! If absent, the points stay on the biunit hexahedron.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! Jacobi parameter in x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! Jacobi parameter in x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! ultraspherical parameter in x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! Jacobi parameter in y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! Jacobi parameter in y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! ultraspherical parameter in y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! Jacobi parameter in z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! Jacobi parameter in z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! ultraspherical parameter in z direction
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! interpolation points in xij format.
    !! Row 1, 2 and 3 hold the x, y and z coordinates.
    !! Each column is one point.
  END FUNCTION InterpolationPoint_Hexahedron2
END INTERFACE InterpolationPoint_Hexahedron

!----------------------------------------------------------------------------
!                                             InterpolationPoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-10
! summary: Computes the interpolation points of a hexahedron into an
!   existing array, with a separate order and point type per direction.
!
! Computes the same points as [[InterpolationPoint_Hexahedron2]], but
! writes them into the array `ans` instead of allocating a new one.
! The routine sets `nrow` and `ncol` to the part of `ans` it fills.
!
! Changes:
!   - 2026-12-10: Implemented. Before, it stopped the program.
!
! Examples
!
! - [test 2](|base|Hexahedron/examples/InterpolationPoint_Hexahedron__test_2.F90)
!
! See also: [[InterpolationPoint_Hexahedron2]]

INTERFACE InterpolationPoint_Hexahedron_
  MODULE SUBROUTINE InterpolationPoint_Hexahedron2_( &
    p, q, r, ipType1, ipType2, ipType3, ans, nrow, ncol, layout, xij, &
    alpha1, beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3)
    INTEGER(I4B), INTENT(IN) :: p
    !! order in x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order in y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order in z direction
    INTEGER(I4B), INTENT(IN) :: ipType1
    !! interpolation point type in x direction
    INTEGER(I4B), INTENT(IN) :: ipType2
    !! interpolation point type in y direction
    INTEGER(I4B), INTENT(IN) :: ipType3
    !! interpolation point type in z direction
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! interpolation points in xij format.
    !! Row 1, 2 and 3 hold the x, y and z coordinates.
    !! Each column is one point.
    !! It needs at least 3 rows and `(p+1)*(q+1)*(r+1)` columns.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns of `ans` that hold points
    CHARACTER(*), INTENT(IN) :: layout
    !! point ordering, `"VEFC"` or `"INCREASING"`
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! coordinates of the eight vertices of the hexahedron, shape `(3, 8)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! Jacobi parameter in x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! Jacobi parameter in x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! ultraspherical parameter in x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! Jacobi parameter in y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! Jacobi parameter in y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! ultraspherical parameter in y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! Jacobi parameter in z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! Jacobi parameter in z direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! ultraspherical parameter in z direction
  END SUBROUTINE InterpolationPoint_Hexahedron2_
END INTERFACE InterpolationPoint_Hexahedron_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-10
! summary: Reorders the points of a hexahedron grid from IJK order to
!   VEFC order.
!
! The input is a structured grid of points with `(p+1)*(q+1)*(r+1)`
! entries. The grid index `(i, j, k)` runs along the x, y and z
! directions.
!
! The routine writes the points to `temp` in VEFC order.
! This order lists the eight vertices first.
! The points inside the edges follow, then those inside the facets.
! The edges and the facets have the same order as in
! [[EdgeConnectivity_Hexahedron]] and [[FacetConnectivity_Hexahedron]].
! The points inside the cell come last.
!
! If `p`, `q` and `r` are all zero, the grid has one point.
! If any of them is zero, the routine copies the points in IJK order.
!
! Changes:
!   - 2026-12-10: The points inside the bottom facet come before those
!     inside the top facet. Before, it was the other way round.
!
! See also: [[InterpolationPoint_Hexahedron2]]

INTERFACE
  MODULE RECURSIVE PURE SUBROUTINE IJK2VEFC_Hexahedron(xi, eta, zeta, &
                                                       temp, p, q, r)
    REAL(DFP), INTENT(IN) :: xi(:, :, :)
    !! x coordinate of each grid point, shape `(p+1, q+1, r+1)`
    REAL(DFP), INTENT(IN) :: eta(:, :, :)
    !! y coordinate of each grid point, shape `(p+1, q+1, r+1)`
    REAL(DFP), INTENT(IN) :: zeta(:, :, :)
    !! z coordinate of each grid point, shape `(p+1, q+1, r+1)`
    REAL(DFP), INTENT(OUT) :: temp(:, :)
    !! points in VEFC order, shape `(3, (p+1)*(q+1)*(r+1))`.
    !! Rows 1, 2 and 3 hold the x, y and z coordinates.
    INTEGER(I4B), INTENT(IN) :: p
    !! order in x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order in y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order in z direction
  END SUBROUTINE IJK2VEFC_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Returns the monomial coefficients of the ith Lagrange
!   polynomial, built from the interpolation points.
!
! Returns the coefficients of the ith Lagrange polynomial in the
! monomial basis of the hexahedron.
! The function builds the Vandermonde matrix from `xij`, factorizes it
! and solves for the ith polynomial.
!
! The polynomial is 1 at the ith point of `xij` and 0 at the others.
!
! Returns:
!   ans : REAL(DFP) - coefficients, size `SIZE(xij, 2)`
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_1.F90)
!
! See also: [[LagrangeCoeff_Hexahedron1_]], [[LagrangeCoeff_Hexahedron2]]

INTERFACE LagrangeCoeff_Hexahedron
  MODULE FUNCTION LagrangeCoeff_Hexahedron1(order, i, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in x, y and z direction
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, `1 <= i <= SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in xij format, shape `(3, n)`.
    !! `n` is the number of degrees of freedom of the polynomial space.
    REAL(DFP) :: ans(SIZE(xij, 2))
    !! coefficients of the monomials
  END FUNCTION LagrangeCoeff_Hexahedron1
END INTERFACE LagrangeCoeff_Hexahedron

!----------------------------------------------------------------------------
!                                                 LagrangeCoeff_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Computes the monomial coefficients of the ith Lagrange
!   polynomial into an existing array.
!
! Computes the same coefficients as [[LagrangeCoeff_Hexahedron1]], but
! writes them into the array `ans`.
! The routine sets `tsize` to the number of values it writes.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_1.F90)
!
! See also: [[LagrangeCoeff_Hexahedron1]]

INTERFACE LagrangeCoeff_Hexahedron_
  MODULE SUBROUTINE LagrangeCoeff_Hexahedron1_(order, i, xij, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in x, y and z direction
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, `1 <= i <= SIZE(xij, 2)`
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in xij format, shape `(3, n)`.
    !! `n` is the number of degrees of freedom of the polynomial space.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients of the monomials.
    !! Its size must be at least `SIZE(xij, 2)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written to `ans`, equal to `SIZE(xij, 2)`
  END SUBROUTINE LagrangeCoeff_Hexahedron1_
END INTERFACE LagrangeCoeff_Hexahedron_

!----------------------------------------------------------------------------
!                                                   LagrangeCoeff_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Returns the monomial coefficients of the ith Lagrange
!   polynomial, built from the Vandermonde matrix.
!
! Returns the coefficients of the ith Lagrange polynomial in the
! monomial basis of the hexahedron.
! The caller gives the Vandermonde matrix `v`.
! The function factorizes a copy of `v` and solves for the polynomial.
! The matrix `v` stays unchanged.
!
! Use this function when the Vandermonde matrix is already available.
! The polynomial is 1 at the ith interpolation point and 0 at the others.
!
! Returns:
!   ans : REAL(DFP) - coefficients, size `SIZE(v, 1)`
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_1.F90)
!
! See also: [[LagrangeCoeff_Hexahedron2_]], [[LagrangeCoeff_Hexahedron3]]

INTERFACE LagrangeCoeff_Hexahedron
  MODULE FUNCTION LagrangeCoeff_Hexahedron2(order, i, v, isVandermonde) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in x, y and z direction
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix, a square matrix of size `SIZE(v, 1)`
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! only separates this interface from the one that takes `xij`.
    !! The routine ignores its value.
    REAL(DFP) :: ans(SIZE(v, 1))
    !! coefficients of the monomials
  END FUNCTION LagrangeCoeff_Hexahedron2
END INTERFACE LagrangeCoeff_Hexahedron

!----------------------------------------------------------------------------
!                                                 LagrangeCoeff_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Computes the monomial coefficients of the ith Lagrange
!   polynomial from the Vandermonde matrix into an existing array.
!
! Computes the same coefficients as [[LagrangeCoeff_Hexahedron2]], but
! writes them into the array `ans`.
! The routine sets `tsize` to the number of values it writes.
! The matrix `v` stays unchanged.
!
! See also: [[LagrangeCoeff_Hexahedron2]]

INTERFACE LagrangeCoeff_Hexahedron_
  MODULE SUBROUTINE LagrangeCoeff_Hexahedron2_(order, i, v, isVandermonde, &
                                               ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in x, y and z direction
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(IN) :: v(:, :)
    !! Vandermonde matrix, a square matrix of size `SIZE(v, 1)`
    LOGICAL(LGT), INTENT(IN) :: isVandermonde
    !! only separates this interface from the one that takes `xij`.
    !! The routine ignores its value.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients of the monomials.
    !! Its size must be at least `SIZE(v, 1)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written to `ans`, equal to `SIZE(v, 1)`
  END SUBROUTINE LagrangeCoeff_Hexahedron2_
END INTERFACE LagrangeCoeff_Hexahedron_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Returns the monomial coefficients of the ith Lagrange
!   polynomial, built from the LU factors of the Vandermonde matrix.
!
! Returns the coefficients of the ith Lagrange polynomial in the
! monomial basis of the hexahedron.
! The caller gives the LU factors of the Vandermonde matrix.
! The caller also gives the pivot indices.
! The function does not factorize the matrix again.
!
! Use this function to compute many polynomials with one factorization.
! The polynomial is 1 at the ith interpolation point and 0 at the others.
!
! Returns:
!   ans : REAL(DFP) - coefficients, size `SIZE(v, 1)`
!
! See also: [[LagrangeCoeff_Hexahedron2]]

INTERFACE LagrangeCoeff_Hexahedron
  MODULE FUNCTION LagrangeCoeff_Hexahedron3(order, i, v, ipiv) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in x, y and z direction
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix, square, size `SIZE(v, 1)`
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices returned by the LU factorization
    REAL(DFP) :: ans(SIZE(v, 1))
    !! coefficients of the monomials
  END FUNCTION LagrangeCoeff_Hexahedron3
END INTERFACE LagrangeCoeff_Hexahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Computes the monomial coefficients of the ith Lagrange
!   polynomial from the LU factors of the Vandermonde matrix, into an
!   existing array.
!
! Computes the same coefficients as [[LagrangeCoeff_Hexahedron3]], but
! writes them into the array `ans`.
! The subroutine sets `tsize` to the number of values it writes.
!
! See also: [[LagrangeCoeff_Hexahedron3]]

INTERFACE LagrangeCoeff_Hexahedron_
  MODULE SUBROUTINE LagrangeCoeff_Hexahedron3_(order, i, v, ipiv, ans, tsize)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in x, y and z direction
    INTEGER(I4B), INTENT(IN) :: i
    !! index of the Lagrange polynomial, `1 <= i <= SIZE(v, 1)`
    REAL(DFP), INTENT(INOUT) :: v(:, :)
    !! LU factors of the Vandermonde matrix, square, size `SIZE(v, 1)`
    INTEGER(I4B), INTENT(IN) :: ipiv(:)
    !! pivot indices returned by the LU factorization
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! coefficients of the monomials.
    !! Its size must be at least `SIZE(v, 1)`.
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of coefficients written to `ans`, equal to `SIZE(v, 1)`
  END SUBROUTINE LagrangeCoeff_Hexahedron3_
END INTERFACE LagrangeCoeff_Hexahedron_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Returns the coefficients of all Lagrange polynomials, with one
!   order and one polynomial family in all directions.
!
! Returns the coefficients of all Lagrange polynomials of the hexahedron.
! The order is `order` and the polynomial family is `basisType` in the
! x, y and z directions.
! The default family is Monomial.
!
! Column `j` of `ans` holds the coefficients of the jth Lagrange
! polynomial.
! This polynomial is 1 at the jth point of `xij`.
! It is 0 at the other points.
!
! @note
! The number of points in `xij` must equal `(order + 1)**3`.
! @endnote
!
! Changes:
!   - 2026-12-10: Supports the Heirarchical family.
!
! Returns:
!   ans : REAL(DFP) - coefficients, shape `(n, n)` with `n = SIZE(xij, 2)`
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_2.F90)
! - [test 3](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_3.F90)
!   with the Heirarchical family
!
! See also: [[LagrangeCoeff_Hexahedron4_]], [[LagrangeCoeff_Hexahedron5]]

INTERFACE LagrangeCoeff_Hexahedron
  MODULE FUNCTION LagrangeCoeff_Hexahedron4( &
    order, xij, basisType, refHexahedron, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in the x, y and z directions
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in xij format, shape `(3, n)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! polynomial family, the same in all directions.
    !! Use Monomial, Jacobi, Legendre, Lobatto, Chebyshev,
    !! Ultraspherical or Heirarchical. The default is Monomial.
    !! Heirarchical needs `order` of at least 1.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`.
    !! The routine does not use it.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! needed when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! needed when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! needed when `basisType` is Ultraspherical
    REAL(DFP) :: ans(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients, column `j` belongs to the jth Lagrange polynomial
  END FUNCTION LagrangeCoeff_Hexahedron4
END INTERFACE LagrangeCoeff_Hexahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Computes the monomial coefficients of all Lagrange polynomials
!   of one order and one family, into an existing array.
!
! Computes the same coefficients as [[LagrangeCoeff_Hexahedron4]], but
! writes them into the array `ans`.
! The subroutine sets `nrow` and `ncol` to the size of the block it
! fills.
!
! If `basisType` is not supported, the subroutine prints an error
! message and returns. It does not fill `ans` in this case.
!
! Changes:
!   - 2026-12-10: Supports the Heirarchical family.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_2.F90)
! - [test 3](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_3.F90)
!   with the Heirarchical family
!
! See also: [[LagrangeCoeff_Hexahedron4]], [[LagrangeCoeff_Hexahedron5_]]

INTERFACE LagrangeCoeff_Hexahedron_
  MODULE SUBROUTINE LagrangeCoeff_Hexahedron4_( &
    order, xij, basisType, refHexahedron, alpha, beta, lambda, ans, &
    nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the polynomial in the x, y and z directions
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in xij format, shape `(3, n)`.
    !! `n` must equal `(order + 1)**3`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! polynomial family, the same in all directions.
    !! Use Monomial, Jacobi, Legendre, Lobatto, Chebyshev,
    !! Ultraspherical or Heirarchical. The default is Monomial.
    !! Heirarchical needs `order` of at least 1.
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`.
    !! The routine does not use it.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! needed when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! needed when `basisType` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! needed when `basisType` is Ultraspherical
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coefficients, shape at least `(n, n)` with `n = SIZE(xij, 2)`.
    !! Column `j` holds the coefficients of the jth Lagrange polynomial.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, both equal to `SIZE(xij, 2)`
  END SUBROUTINE LagrangeCoeff_Hexahedron4_
END INTERFACE LagrangeCoeff_Hexahedron_

!----------------------------------------------------------------------------
!                                                  LagrangeCoeff_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Returns the coefficients of all Lagrange polynomials, with a
!   separate order and polynomial family in each direction.
!
! Returns the coefficients of all Lagrange polynomials of the hexahedron.
! The polynomial order is `p`, `q` and `r` in the x, y and z directions.
! The basis is the tensor product of three one-dimensional families.
! The families may differ in each direction.
!
! Column `j` of `ans` holds the coefficients of the jth Lagrange
! polynomial.
! This polynomial is 1 at the jth point of `xij`.
! It is 0 at the other points.
! The basis function `ii + (p+1)*(jj-1) + (p+1)*(q+1)*(kk-1)` is the
! product of function `ii` in x, `jj` in y and `kk` in z.
! The coefficient rows follow this order.
! For the Heirarchical family the rows follow the column order of
! [[HeirarchicalBasis_Hexahedron2]].
!
! @note
! The number of points in `xij` must equal `(p + 1) * (q + 1) * (r + 1)`.
! @endnote
!
! Changes:
!   - 2026-12-10: `basisType1`, `basisType2` and `basisType3` are
!     optional. The default is Monomial.
!   - 2026-12-10: Supports the Heirarchical family.
!
! Returns:
!   ans : REAL(DFP) - coefficients, shape `(n, n)` with `n = SIZE(xij, 2)`
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_2.F90)
! - [test 3](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_3.F90)
!   with the Heirarchical family
!
! See also: [[LagrangeCoeff_Hexahedron5_]], [[LagrangeCoeff_Hexahedron4]]

INTERFACE LagrangeCoeff_Hexahedron
  MODULE FUNCTION LagrangeCoeff_Hexahedron5( &
    p, q, r, xij, basisType1, basisType2, basisType3, alpha1, beta1, &
    lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3, refHexahedron) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the polynomial in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the polynomial in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the polynomial in the z direction
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in xij format, shape `(3, n)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType1
    !! polynomial family in the x direction.
    !! Use Monomial, Jacobi, Legendre, Lobatto, Chebyshev,
    !! Ultraspherical or Heirarchical. The default is Monomial.
    !! Use Heirarchical in all three directions or in none.
    !! It needs orders of at least 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType2
    !! polynomial family in the y direction.
    !! The choices and the default are the same as for `basisType1`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType3
    !! polynomial family in the z direction.
    !! The choices and the default are the same as for `basisType1`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! needed when `basisType1` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! needed when `basisType2` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! needed when `basisType3` is Ultraspherical
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`.
    !! The routine does not use it.
    REAL(DFP) :: ans(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficients, column `j` belongs to the jth Lagrange polynomial
  END FUNCTION LagrangeCoeff_Hexahedron5
END INTERFACE LagrangeCoeff_Hexahedron

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:   2023-07-10
! summary: Computes the monomial coefficients of all Lagrange polynomials
!   with a separate order and family in each direction, into an existing
!   array.
!
! Computes the same coefficients as [[LagrangeCoeff_Hexahedron5]], but
! writes them into the array `ans`.
! The subroutine sets `nrow` and `ncol` to the size of the block it
! fills.
!
! If a `basisType` value is not supported, the subroutine prints an error
! message and returns. It does not fill `ans` in this case.
!
! Changes:
!   - 2026-12-10: `basisType1`, `basisType2` and `basisType3` are
!     optional. The default is Monomial.
!   - 2026-12-10: Supports the Heirarchical family.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_2.F90)
! - [test 3](|base|Hexahedron/examples/LagrangeCoeff_Hexahedron_test_3.F90)
!   with the Heirarchical family
!
! See also: [[LagrangeCoeff_Hexahedron5]]

INTERFACE LagrangeCoeff_Hexahedron_
  MODULE SUBROUTINE LagrangeCoeff_Hexahedron5_( &
    p, q, r, xij, basisType1, basisType2, basisType3, alpha1, beta1, &
    lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3, refHexahedron, &
    ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the polynomial in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the polynomial in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the polynomial in the z direction
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! interpolation points in xij format, shape `(3, n)`.
    !! `n` must equal `(p + 1) * (q + 1) * (r + 1)`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType1
    !! polynomial family in the x direction.
    !! Use Monomial, Jacobi, Legendre, Lobatto, Chebyshev,
    !! Ultraspherical or Heirarchical. The default is Monomial.
    !! Use Heirarchical in all three directions or in none.
    !! It needs orders of at least 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType2
    !! polynomial family in the y direction.
    !! The choices and the default are the same as for `basisType1`.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType3
    !! polynomial family in the z direction.
    !! The choices and the default are the same as for `basisType1`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! needed when `basisType1` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! needed when `basisType2` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! needed when `basisType3` is Ultraspherical
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`.
    !! The routine does not use it.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! coefficients, shape at least `(n, n)` with `n = SIZE(xij, 2)`.
    !! Column `j` holds the coefficients of the jth Lagrange polynomial.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written, both equal to `SIZE(xij, 2)`
  END SUBROUTINE LagrangeCoeff_Hexahedron5_
END INTERFACE LagrangeCoeff_Hexahedron_

!----------------------------------------------------------------------------
!                                            TensorProdBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-27
! summary: Returns the tensor product basis on the biunit hexahedron at
!   given points.
!
! Evaluates all tensor product basis functions at the points `xij`.
! Each basis function is a product of three one-dimensional
! polynomials.
! Each of the x, y and z directions contributes one polynomial.
! The polynomial family can differ in each direction.
!
! The basis function `k1 + (p+1)*(k2-1) + (p+1)*(q+1)*(k3-1)` is the
! product of the function `k1` in `x`, `k2` in `y` and `k3` in `z`.
! Its column in `ans` has this index.
!
! The generic name `OrthogonalBasis_Hexahedron` calls this function too.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/TensorProdBasis_Hexahedron_test_1.F90)
!   with monomial and Legendre bases
! - [test 2](|base|Hexahedron/examples/TensorProdBasis_Hexahedron_test_2.F90)
!   with order 0
!
! See also: [[TensorProdBasis_Hexahedron1_]]

INTERFACE TensorProdBasis_Hexahedron
  MODULE FUNCTION TensorProdBasis_Hexahedron1( &
    p, q, r, xij, basisType1, basisType2, basisType3, alpha1, beta1, &
    lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! highest order in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! highest order in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! highest order in the z direction
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! evaluation points in xij format, shape `(3, n)`
    INTEGER(I4B), INTENT(IN) :: basisType1, basisType2, basisType3
    !! polynomial family in the x, y and z directions.
    !! Use Monomial, Jacobi, Legendre, Chebyshev, Ultraspherical or
    !! Heirarchical.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! needed when `basisType1` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! needed when `basisType2` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! needed when `basisType3` is Ultraspherical
    REAL(DFP) :: ans(SIZE(xij, 2), (p + 1) * (q + 1) * (r + 1))
    !! tensor basis, one row per point and one column per basis function
  END FUNCTION TensorProdBasis_Hexahedron1
END INTERFACE TensorProdBasis_Hexahedron

INTERFACE OrthogonalBasis_Hexahedron
  MODULE PROCEDURE TensorProdBasis_Hexahedron1
END INTERFACE OrthogonalBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                OrthogonalBasis_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-27
! summary: Computes the tensor product basis on the biunit hexahedron at
!   given points, into an existing array.
!
! Evaluates the same basis as [[TensorProdBasis_Hexahedron1]], but writes
! it into the array `ans`.
! The subroutine sets `nrow` and `ncol` to the size of the block it
! fills.
!
! The generic names `OrthogonalBasis_Hexahedron_` and
! `TensorProdBasis_Hexahedron_` both call this subroutine.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/TensorProdBasis_Hexahedron__test_1.F90)
!
! See also: [[TensorProdBasis_Hexahedron1]]

INTERFACE TensorProdBasis_Hexahedron_
  MODULE SUBROUTINE TensorProdBasis_Hexahedron1_( &
    p, q, r, xij, basisType1, basisType2, basisType3, ans, nrow, ncol, &
    alpha1, beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3)
    INTEGER(I4B), INTENT(IN) :: p
    !! highest order in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! highest order in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! highest order in the z direction
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! evaluation points in xij format, shape `(3, n)`
    INTEGER(I4B), INTENT(IN) :: basisType1, basisType2, basisType3
    !! polynomial family in the x, y and z directions.
    !! Use Monomial, Jacobi, Legendre, Chebyshev, Ultraspherical or
    !! Heirarchical.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! tensor basis, one row per point and one column per basis function.
    !! Its shape must be at least `(nrow, ncol)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow = SIZE(xij, 2)`
    !! `ncol = (p + 1) * (q + 1) * (r + 1)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! needed when `basisType1` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! needed when `basisType1` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! needed when `basisType2` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! needed when `basisType2` is Ultraspherical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! needed when `basisType3` is Jacobi
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! needed when `basisType3` is Ultraspherical
  END SUBROUTINE TensorProdBasis_Hexahedron1_
END INTERFACE TensorProdBasis_Hexahedron_

INTERFACE OrthogonalBasis_Hexahedron_
  MODULE PROCEDURE TensorProdBasis_Hexahedron1_
END INTERFACE OrthogonalBasis_Hexahedron_

!----------------------------------------------------------------------------
!                                            TensorProdBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-27
! summary: Returns the tensor product basis on the biunit hexahedron at
!   the points of a grid.
!
! Evaluates the tensor product basis at the grid formed by the
! coordinates `x`, `y` and `z`. The grid has `SIZE(x) * SIZE(y) * SIZE(z)`
! points. The `x` index runs fastest, then the `y` index, then the `z`
! index.
!
! The basis function `k1 + (p+1)*(k2-1) + (p+1)*(q+1)*(k3-1)` is the
! product of the function `k1` in `x`, `k2` in `y` and `k3` in `z`.
! Each factor has the polynomial family set by `basisType1`,
! `basisType2` and `basisType3`.
!
! Changes:
!   - 2026-12-10: The result has one row per grid point. Before, it had
!     only `SIZE(x) * SIZE(y)` rows.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/TensorProdBasis_Hexahedron_test_1.F90)
! - [test 3](|base|Hexahedron/examples/TensorProdBasis_Hexahedron_test_3.F90)
!   with a grid of points
!
! See also: [[TensorProdBasis_Hexahedron1]]

INTERFACE TensorProdBasis_Hexahedron
  MODULE FUNCTION TensorProdBasis_Hexahedron2( &
    p, q, r, x, y, z, basisType1, basisType2, basisType3, alpha1, beta1, &
    lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! highest order in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! highest order in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! highest order in the z direction
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! coordinates of the grid in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: basisType1, basisType2, basisType3
    !! polynomial family in the x, y and z directions.
    !! Use Monomial, Jacobi, Legendre, Chebyshev, Ultraspherical or
    !! Heirarchical.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! parameters for the x direction.
    !! Jacobi uses `alpha1` and `beta1`.
    !! Ultraspherical uses `lambda1`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! parameters for the y direction, used as `alpha1`, `beta1`, `lambda1`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! parameters for the z direction, used as `alpha1`, `beta1`, `lambda1`
    REAL(DFP) :: ans(SIZE(x) * SIZE(y) * SIZE(z), &
                     (p + 1) * (q + 1) * (r + 1))
    !! tensor basis, one row per grid point and one column per basis
    !! function
  END FUNCTION TensorProdBasis_Hexahedron2
END INTERFACE TensorProdBasis_Hexahedron

INTERFACE OrthogonalBasis_Hexahedron
  MODULE PROCEDURE TensorProdBasis_Hexahedron2
END INTERFACE OrthogonalBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                OrthogonalBasis_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-27
! summary: Computes the tensor product basis on the biunit hexahedron at
!   the points of a grid, into an existing array.
!
! Evaluates the same basis as [[TensorProdBasis_Hexahedron2]], but writes
! it into the array `ans`.
! The subroutine sets `nrow` and `ncol` to the size of the block it
! fills.
!
! The evaluation points form the grid of the coordinates `x`, `y` and `z`.
! The `x` index runs fastest, then the `y` index, then the `z` index.
!
! See also: [[TensorProdBasis_Hexahedron1_]]

INTERFACE TensorProdBasis_Hexahedron_
  MODULE SUBROUTINE TensorProdBasis_Hexahedron2_( &
    p, q, r, x, y, z, basisType1, basisType2, basisType3, ans, nrow, ncol, &
    alpha1, beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3)
    INTEGER(I4B), INTENT(IN) :: p
    !! highest order in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! highest order in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! highest order in the z direction
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! coordinates of the grid in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: basisType1, basisType2, basisType3
    !! polynomial family in the x, y and z directions.
    !! Use Monomial, Jacobi, Legendre, Chebyshev, Ultraspherical or
    !! Heirarchical.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! tensor basis, one row per point and one column per basis function.
    !! Its shape must be at least `(nrow, ncol)`.
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! `nrow = SIZE(x) * SIZE(y) * SIZE(z)`
    !! `ncol = (p + 1) * (q + 1) * (r + 1)`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! parameters for the x direction.
    !! Jacobi uses `alpha1` and `beta1`.
    !! Ultraspherical uses `lambda1`.
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! parameters for the y direction, used as `alpha1`, `beta1`, `lambda1`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! parameters for the z direction, used as `alpha1`, `beta1`, `lambda1`
  END SUBROUTINE TensorProdBasis_Hexahedron2_
END INTERFACE TensorProdBasis_Hexahedron_

INTERFACE OrthogonalBasis_Hexahedron_
  MODULE PROCEDURE TensorProdBasis_Hexahedron2_
END INTERFACE OrthogonalBasis_Hexahedron_

!----------------------------------------------------------------------------
!                                                    VertexBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the trilinear vertex basis functions on the biunit
!   hexahedron.
!
! Evaluates the eight trilinear basis functions of the vertices at a set
! of points. The point `i` has the coordinates `(x(i), y(i), z(i))`.
!
! The function `ans(:, v)` is 1 at vertex `v` and 0 at the other seven
! vertices. The vertices follow the reference hexahedron numbering.
! Vertices 1 to 4 lie on the face `z = -1`. Vertices 5 to 8 lie above
! them on the face `z = 1`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/VertexBasis_Hexahedron_test_1.F90)

INTERFACE VertexBasis_Hexahedron
  MODULE PURE FUNCTION VertexBasis_Hexahedron1(x, y, z) RESULT(ans)
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points.
    !! The three arrays must have the same size.
    REAL(DFP) :: ans(SIZE(x), 8)
    !! values of the vertex basis functions, one row per point.
    !! Column `v` holds the basis function of vertex `v`.
  END FUNCTION VertexBasis_Hexahedron1
END INTERFACE VertexBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                    VertexBasis_Hexahedron2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the trilinear vertex basis functions on the biunit
!   hexahedron, from Lobatto polynomials.
!
! Builds the eight trilinear vertex basis functions from Lobatto
! polynomials that are already evaluated. Row `i` of `L1`, `L2` and `L3`
! belongs to the point `i`. The function reads only columns 0 and 1.
! They belong to the ends -1 and +1 of the interval.
!
! The function `ans(:, v)` is 1 at vertex `v` and 0 at the other seven
! vertices. The vertices follow the reference hexahedron numbering.
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, 8)
!
! See also: [[VertexBasis_Hexahedron1]]

INTERFACE
  MODULE PURE FUNCTION VertexBasis_Hexahedron2(L1, L2, L3) RESULT(ans)
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials at the x, y and z coordinates of the points.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP) :: ans(SIZE(L1, 1), 8)
    !! values of the vertex basis functions, one row per point.
    !! Column `v` holds the basis function of vertex `v`.
  END FUNCTION VertexBasis_Hexahedron2
END INTERFACE

!----------------------------------------------------------------------------
!                                            VertexBasisGradient_Hexahedron2
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the vertex basis functions on the
!   biunit hexahedron, from Lobatto polynomials.
!
! Computes the gradient of the eight trilinear vertex basis functions.
! The input Lobatto polynomials and their derivatives are already
! evaluated. Row `i` of each input belongs to the point `i`.
! The function reads only columns 0 and 1 of each input. They belong
! to the ends -1 and +1 of the interval.
!
! The vertices follow the reference hexahedron numbering.
!
! Returns:
!   ans : REAL(DFP) - the gradient, size (points, 8, 3)
!
! See also: [[VertexBasis_Hexahedron2]]

INTERFACE
  MODULE PURE FUNCTION VertexBasisGradient_Hexahedron2( &
    L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials at the x, y and z coordinates of the points.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials, same layout as `L1`,
    !! `L2` and `L3`
    REAL(DFP) :: ans(SIZE(L1, 1), 8, 3)
    !! gradient values, `ans(i, v, :)` is the gradient of the basis
    !! function of vertex `v` at point `i`
  END FUNCTION VertexBasisGradient_Hexahedron2
END INTERFACE

!----------------------------------------------------------------------------
!                                                    VertexBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the trilinear vertex basis functions on the biunit
!   hexahedron, with the points stored in one array.
!
! Evaluates the eight trilinear basis functions of the vertices at a set
! of points. The point `i` has the coordinates `xij(:, i)`.
!
! The function `ans(:, v)` is 1 at vertex `v` and 0 at the other seven
! vertices. The vertices follow the reference hexahedron numbering.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/VertexBasis_Hexahedron_test_1.F90)
!
! See also: [[VertexBasis_Hexahedron1]]

INTERFACE VertexBasis_Hexahedron
  MODULE PURE FUNCTION VertexBasis_Hexahedron3(xij) RESULT(ans)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! coordinates of the points, `xij(1:3, i)` is the point `i`.
    !! The first dimension must be at least 3.
    REAL(DFP) :: ans(SIZE(xij, 2), 8)
    !! values of the vertex basis functions, one row per point.
    !! Column `v` holds the basis function of vertex `v`.
  END FUNCTION VertexBasis_Hexahedron3
END INTERFACE VertexBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                     xEdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to the
!   x axis, evaluated at points.
!
! Evaluates the edge basis functions at the points `(x(i), y(i), z(i))`.
! Each function is the product of a Lobatto polynomial in `x` and two
! linear functions. The linear functions of `y` and `z` equal 1 on the
! edge and 0 on the other edges.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The columns hold the functions of
! edge 1 first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `y = -1`, `z = -1`.
! 2. Edge 2: `y = 1`, `z = -1`.
! 3. Edge 3: `y = -1`, `z = 1`.
! 4. Edge 4: `y = 1`, `z = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` columns, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[EdgeBasis_Hexahedron]]

INTERFACE xEdgeBasis_Hexahedron
  MODULE PURE FUNCTION xEdgeBasis_Hexahedron1( &
    pe1, pe2, pe3, pe4, x, y, z) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    REAL(DFP) :: ans(SIZE(x), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION xEdgeBasis_Hexahedron1
END INTERFACE xEdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                   xEdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to the
!   x axis, from Lobatto polynomials evaluated at the points.
!
! Builds the edge basis functions from Lobatto polynomials that are
! already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. Columns 0 and 1 are linear functions. Column 0 equals 1 at
! the end -1 and column 1 equals 1 at the end +1. They select the edge.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `y = -1`, `z = -1`.
! 2. Edge 2: `y = 1`, `z = -1`.
! 3. Edge 3: `y = -1`, `z = 1`.
! 4. Edge 4: `y = 1`, `z = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[xEdgeBasis_Hexahedron1]]

INTERFACE xEdgeBasis_Hexahedron
  MODULE PURE FUNCTION xEdgeBasis_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION xEdgeBasis_Hexahedron2
END INTERFACE xEdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                             xEdgeBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on the four edges
!   parallel to the x axis.
!
! Computes the gradient of the edge basis functions from Lobatto
! polynomials and their derivatives that are already evaluated.
! Row `i` of each input belongs to the point `i`.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `y = -1`, `z = -1`.
! 2. Edge 2: `y = 1`, `z = -1`.
! 3. Edge 3: `y = -1`, `z = 1`.
! 4. Edge 4: `y = 1`, `z = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the gradient, size (points, functions, 3)
!
! See also: [[xEdgeBasis_Hexahedron2]]

INTERFACE xEdgeBasisGradient_Hexahedron
  MODULE PURE FUNCTION xEdgeBasisGradient_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials, same layout as `L1`,
    !! `L2` and `L3`
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4, 3)
    !! gradient values, `ans(i, j, :)` is the gradient of function `j`
    !! at point `i`
  END FUNCTION xEdgeBasisGradient_Hexahedron2
END INTERFACE xEdgeBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                     yEdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to the
!   y axis, evaluated at points.
!
! Evaluates the edge basis functions at the points `(x(i), y(i), z(i))`.
! Each function is the product of a Lobatto polynomial in `y` and two
! linear functions. The linear functions of `x` and `z` equal 1 on the
! edge and 0 on the other edges.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The columns hold the functions of
! edge 1 first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `x = -1`, `z = -1`.
! 2. Edge 2: `x = 1`, `z = -1`.
! 3. Edge 3: `x = -1`, `z = 1`.
! 4. Edge 4: `x = 1`, `z = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` columns, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[EdgeBasis_Hexahedron]]

INTERFACE yEdgeBasis_Hexahedron
  MODULE PURE FUNCTION yEdgeBasis_Hexahedron1( &
    pe1, pe2, pe3, pe4, x, y, z) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    REAL(DFP) :: ans(SIZE(x), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION yEdgeBasis_Hexahedron1
END INTERFACE yEdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                   yEdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to the
!   y axis, from Lobatto polynomials evaluated at the points.
!
! Builds the edge basis functions from Lobatto polynomials that are
! already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. Columns 0 and 1 are linear functions. Column 0 equals 1 at
! the end -1 and column 1 equals 1 at the end +1. They select the edge.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `x = -1`, `z = -1`.
! 2. Edge 2: `x = 1`, `z = -1`.
! 3. Edge 3: `x = -1`, `z = 1`.
! 4. Edge 4: `x = 1`, `z = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[yEdgeBasis_Hexahedron1]]

INTERFACE yEdgeBasis_Hexahedron
  MODULE PURE FUNCTION yEdgeBasis_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION yEdgeBasis_Hexahedron2
END INTERFACE yEdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                             yEdgeBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on the four edges
!   parallel to the y axis.
!
! Computes the gradient of the edge basis functions from Lobatto
! polynomials and their derivatives that are already evaluated.
! Row `i` of each input belongs to the point `i`.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `x = -1`, `z = -1`.
! 2. Edge 2: `x = 1`, `z = -1`.
! 3. Edge 3: `x = -1`, `z = 1`.
! 4. Edge 4: `x = 1`, `z = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the gradient, size (points, functions, 3)
!
! See also: [[yEdgeBasis_Hexahedron2]]

INTERFACE yEdgeBasisGradient_Hexahedron
  MODULE PURE FUNCTION yEdgeBasisGradient_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials, same layout as `L1`,
    !! `L2` and `L3`
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4, 3)
    !! gradient values, `ans(i, j, :)` is the gradient of function `j`
    !! at point `i`
  END FUNCTION yEdgeBasisGradient_Hexahedron2
END INTERFACE yEdgeBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                     zEdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to the
!   z axis, evaluated at points.
!
! Evaluates the edge basis functions at the points `(x(i), y(i), z(i))`.
! Each function is the product of a Lobatto polynomial in `z` and two
! linear functions. The linear functions of `x` and `y` equal 1 on the
! edge and 0 on the other edges.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The columns hold the functions of
! edge 1 first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `x = -1`, `y = -1`.
! 2. Edge 2: `x = 1`, `y = -1`.
! 3. Edge 3: `x = -1`, `y = 1`.
! 4. Edge 4: `x = 1`, `y = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` columns, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[EdgeBasis_Hexahedron]]

INTERFACE zEdgeBasis_Hexahedron
  MODULE PURE FUNCTION zEdgeBasis_Hexahedron1( &
    pe1, pe2, pe3, pe4, x, y, z) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    REAL(DFP) :: ans(SIZE(x), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION zEdgeBasis_Hexahedron1
END INTERFACE zEdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                     zEdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to the
!   z axis, from Lobatto polynomials evaluated at the points.
!
! Builds the edge basis functions from Lobatto polynomials that are
! already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. Columns 0 and 1 are linear functions. Column 0 equals 1 at
! the end -1 and column 1 equals 1 at the end +1. They select the edge.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `x = -1`, `y = -1`.
! 2. Edge 2: `x = 1`, `y = -1`.
! 3. Edge 3: `x = -1`, `y = 1`.
! 4. Edge 4: `x = 1`, `y = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[zEdgeBasis_Hexahedron1]]

INTERFACE zEdgeBasis_Hexahedron
  MODULE PURE FUNCTION zEdgeBasis_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION zEdgeBasis_Hexahedron2
END INTERFACE zEdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                             zEdgeBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on the four edges
!   parallel to the z axis.
!
! Computes the gradient of the edge basis functions from Lobatto
! polynomials and their derivatives that are already evaluated.
! Row `i` of each input belongs to the point `i`.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! The four edges lie at these positions.
!
! 1. Edge 1: `x = -1`, `y = -1`.
! 2. Edge 2: `x = 1`, `y = -1`.
! 3. Edge 3: `x = -1`, `y = 1`.
! 4. Edge 4: `x = 1`, `y = 1`.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the gradient, size (points, functions, 3)
!
! See also: [[zEdgeBasis_Hexahedron2]]

INTERFACE zEdgeBasisGradient_Hexahedron
  MODULE PURE FUNCTION zEdgeBasisGradient_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials, same layout as `L1`,
    !! `L2` and `L3`
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4, 3)
    !! gradient values, `ans(i, j, :)` is the gradient of function `j`
    !! at point `i`
  END FUNCTION zEdgeBasisGradient_Hexahedron2
END INTERFACE zEdgeBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                      EdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to one
!   axis, evaluated at points.
!
! Evaluates the edge basis functions at the points `(x(i), y(i), z(i))`.
! The argument `dim` selects the axis of the four edges.
!
! 1. `dim = 1` gives the edges parallel to the x axis.
! 2. `dim = 2` gives the edges parallel to the y axis.
! 3. `dim = 3` gives the edges parallel to the z axis.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The columns hold the functions of
! edge 1 first, then those of edges 2, 3 and 4.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` columns, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! @warning
! `dim` must be 1, 2 or 3. For any other value `ans` is not set.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[xEdgeBasis_Hexahedron]], [[yEdgeBasis_Hexahedron]],
! [[zEdgeBasis_Hexahedron]]

INTERFACE EdgeBasis_Hexahedron
  MODULE PURE FUNCTION EdgeBasis_Hexahedron1( &
    pe1, pe2, pe3, pe4, x, y, z, dim) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the four edges: 1 for x, 2 for y, 3 for z
    REAL(DFP) :: ans(SIZE(x), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION EdgeBasis_Hexahedron1
END INTERFACE EdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                      EdgeBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the four edges parallel to one
!   axis, from Lobatto polynomials evaluated at the points.
!
! Builds the edge basis functions from Lobatto polynomials that are
! already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. The argument `dim` selects the axis of the four edges.
!
! 1. `dim = 1` gives the edges parallel to the x axis.
! 2. `dim = 2` gives the edges parallel to the y axis.
! 3. `dim = 3` gives the edges parallel to the z axis.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! @warning
! `dim` must be 1, 2 or 3. For any other value `ans` is not set.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/EdgeBasis_Hexahedron_test_1.F90)
!
! See also: [[EdgeBasis_Hexahedron1]]

INTERFACE EdgeBasis_Hexahedron
  MODULE PURE FUNCTION EdgeBasis_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3, dim) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the four edges: 1 for x, 2 for y, 3 for z
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION EdgeBasis_Hexahedron2
END INTERFACE EdgeBasis_Hexahedron

!----------------------------------------------------------------------------
!                                             EdgeBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on the four edges
!   parallel to one axis.
!
! Computes the gradient of the edge basis functions from Lobatto
! polynomials and their derivatives that are already evaluated.
! Row `i` of each input belongs to the point `i`. The argument `dim`
! selects the axis of the four edges.
!
! 1. `dim = 1` gives the edges parallel to the x axis.
! 2. `dim = 2` gives the edges parallel to the y axis.
! 3. `dim = 3` gives the edges parallel to the z axis.
!
! Edge `e` has order `pe<e>`. It gives the functions of degree 2 up to
! `pe<e>`, so `pe<e> - 1` functions. The functions of edge 1 come
! first, then those of edges 2, 3 and 4.
!
! @note
! The result has `pe1 + pe2 + pe3 + pe4 - 4` functions, so each order
! must be at least 1. An edge of order 1 adds no function.
! @endnote
!
! @warning
! `dim` must be 1, 2 or 3. For any other value `ans` is not set.
! @endwarning
!
! Returns:
!   ans : REAL(DFP) - the gradient, size (points, functions, 3)
!
! See also: [[EdgeBasis_Hexahedron2]]

INTERFACE EdgeBasisGradient_Hexahedron
  MODULE PURE FUNCTION EdgeBasisGradient_Hexahedron2( &
    pe1, pe2, pe3, pe4, L1, L2, L3, dL1, dL2, dL3, dim) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pe1
    !! order on edge e1, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe2
    !! order on edge e2, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe3
    !! order on edge e3, it should be greater than 1
    INTEGER(I4B), INTENT(IN) :: pe4
    !! order on edge e4, it should be greater than 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials, same layout as `L1`,
    !! `L2` and `L3`
    INTEGER(I4B), INTENT(IN) :: dim
    !! axis of the four edges: 1 for x, 2 for y, 3 for z
    REAL(DFP) :: ans(SIZE(L1, 1), pe1 + pe2 + pe3 + pe4 - 4, 3)
    !! gradient values, `ans(i, j, :)` is the gradient of function `j`
    !! at point `i`
  END FUNCTION EdgeBasisGradient_Hexahedron2
END INTERFACE EdgeBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                    xyFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the two facets normal to the
!   z axis, evaluated at points.
!
! Evaluates the facet basis functions at the points `(x(i), y(i), z(i))`.
! Each function is the product of a Lobatto polynomial in `x`, a Lobatto
! polynomial in `y` and a linear function of `z`. The linear function
! equals 1 on the facet and 0 on the opposite facet.
!
! The order is `n1` along the x axis and `n2` along the y axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions, with the polynomial of
! `x` as the outer index. The first group belongs to the facet
! `z = -1`. The second group belongs to the facet `z = 1`.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
!
! See also: [[xyFacetBasis_Hexahedron2]]

INTERFACE xyFacetBasis_Hexahedron
  MODULE PURE FUNCTION xyFacetBasis_Hexahedron1( &
    n1, n2, x, y, z) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the y axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    REAL(DFP) :: ans( &
      & SIZE(x), &
      & (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION xyFacetBasis_Hexahedron1
END INTERFACE xyFacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                    xyFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the two facets normal to the
!   z axis, from Lobatto polynomials evaluated at the points.
!
! Builds the facet basis functions from Lobatto polynomials that are
! already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. Columns 0 and 1 of `L3` are linear functions. Column 0
! equals 1 at the end -1 and column 1 equals 1 at the end +1. They
! select the facet.
!
! The order is `n1` along the x axis and `n2` along the y axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions, with the polynomial of
! `x` as the outer index. The first group belongs to the facet
! `z = -1`. The second group belongs to the facet `z = 1`.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
!
! See also: [[xyFacetBasis_Hexahedron1]]

INTERFACE xyFacetBasis_Hexahedron
  MODULE PURE FUNCTION xyFacetBasis_Hexahedron2( &
    n1, n2, L1, L2, L3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the y axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    !! `L1` needs columns up to `n1` and `L2` up to `n2`.
    REAL(DFP) :: ans( &
      & SIZE(L1, 1), &
      & (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION xyFacetBasis_Hexahedron2
END INTERFACE xyFacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                    xyFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on the two facets
!   normal to the z axis.
!
! Computes the gradient of the facet basis functions from Lobatto
! polynomials and their derivatives that are already evaluated.
! Row `i` of each input belongs to the point `i`.
!
! The order is `n1` along the x axis and `n2` along the y axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions, with the polynomial of
! `x` as the outer index. The first group belongs to the facet
! `z = -1`. The second group belongs to the facet `z = 1`.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` functions, so each order
! must be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the gradient, size (points, functions, 3)
!
! See also: [[xyFacetBasis_Hexahedron2]]

INTERFACE xyFacetBasisGradient_Hexahedron
  MODULE PURE FUNCTION xyFacetBasisGradient_Hexahedron2( &
    n1, n2, L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the y axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    !! `L1` needs columns up to `n1` and `L2` up to `n2`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials, same layout as `L1`,
    !! `L2` and `L3`
    REAL(DFP) :: ans( &
      & SIZE(L1, 1), &
      & (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B, 3)
    !! gradient values, `ans(i, j, :)` is the gradient of function `j`
    !! at point `i`
  END FUNCTION xyFacetBasisGradient_Hexahedron2
END INTERFACE xyFacetBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                    yzFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the two facets normal to the
!   x axis, evaluated at points.
!
! Evaluates the facet basis functions at the points `(x(i), y(i), z(i))`.
! Each function is the product of a Lobatto polynomial in `y`, a Lobatto
! polynomial in `z` and a linear function of `x`. The linear function
! equals 1 on the facet and 0 on the opposite facet.
!
! The order is `n1` along the y axis and `n2` along the z axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions, with the polynomial of
! `y` as the outer index. The first group belongs to the facet
! `x = -1`. The second group belongs to the facet `x = 1`.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
!
! See also: [[yzFacetBasis_Hexahedron2]]

INTERFACE yzFacetBasis_Hexahedron
  MODULE PURE FUNCTION yzFacetBasis_Hexahedron1( &
    n1, n2, x, y, z) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the y axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    REAL(DFP) :: ans( &
      & SIZE(x), &
      & (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION yzFacetBasis_Hexahedron1
END INTERFACE yzFacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                    yzFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the two facets normal to the
!   x axis, from Lobatto polynomials evaluated at the points.
!
! Builds the facet basis functions from Lobatto polynomials that are
! already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. Columns 0 and 1 of `L1` are linear functions. Column 0
! equals 1 at the end -1 and column 1 equals 1 at the end +1. They
! select the facet.
!
! The order is `n1` along the y axis and `n2` along the z axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions, with the polynomial of
! `y` as the outer index. The first group belongs to the facet
! `x = -1`. The second group belongs to the facet `x = 1`.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
!
! See also: [[yzFacetBasis_Hexahedron1]]

INTERFACE yzFacetBasis_Hexahedron
  MODULE PURE FUNCTION yzFacetBasis_Hexahedron2( &
    n1, n2, L1, L2, L3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the y axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    !! `L2` needs columns up to `n1` and `L3` up to `n2`.
    REAL(DFP) :: ans( &
      & SIZE(L1, 1), &
      & (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION yzFacetBasis_Hexahedron2
END INTERFACE yzFacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                            yzFacetBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on the two facets
!   normal to the x axis, from Lobatto polynomials and their derivatives.
!
! Computes the gradient of the functions of [[yzFacetBasis_Hexahedron2]]
! at the points. The functions and their order are the same.
!
! The order is `n1` along the y axis and `n2` along the z axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions. The first group belongs to
! the facet `x = -1`. The second group belongs to the facet `x = 1`. The
! value `ans(i, j, k)` is the derivative of function `j` at point `i`
! with respect to the coordinate `k`. Here 1, 2 and 3 mean x, y and z.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the gradient values, size (points, functions, 3)
!
! See also: [[yzFacetBasis_Hexahedron2]]

INTERFACE yzFacetBasisGradient_Hexahedron
  MODULE PURE FUNCTION yzFacetBasisGradient_Hexahedron2( &
    n1, n2, L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the y axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! `L2` needs columns up to `n1` and `L3` up to `n2`. Columns 0 and 1
    !! of `L1` are the linear functions that select the facet.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials in x, y and z direction.
    !! They have the same layout as `L1`, `L2` and `L3`.
    REAL(DFP) :: ans( &
      & SIZE(L1, 1), &
      & (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B, 3)
    !! gradient values, `ans(i, j, k)` is the derivative of function `j`
    !! at point `i` with respect to the coordinate `k`
  END FUNCTION yzFacetBasisGradient_Hexahedron2
END INTERFACE yzFacetBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                    xzFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the two facets normal to the
!   y axis, evaluated at points.
!
! Evaluates the facet basis functions at the points `(x(i), y(i), z(i))`.
! Each function is the product of a Lobatto polynomial in `x`, a Lobatto
! polynomial in `z` and a linear function of `y`. The linear function
! equals 1 on the facet and 0 on the opposite facet.
!
! The order is `n1` along the x axis and `n2` along the z axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions, with the polynomial of
! `x` as the outer index. The first group belongs to the facet
! `y = -1`. The second group belongs to the facet `y = 1`.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
!
! See also: [[xzFacetBasis_Hexahedron2]]

INTERFACE xzFacetBasis_Hexahedron
  MODULE PURE FUNCTION xzFacetBasis_Hexahedron1( &
    n1, n2, x, y, z) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    REAL(DFP) :: ans(SIZE(x), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION xzFacetBasis_Hexahedron1
END INTERFACE xzFacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                    xzFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on the two facets normal to the
!   y axis, from Lobatto polynomials evaluated at the points.
!
! Builds the facet basis functions from Lobatto polynomials that are
! already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. Columns 0 and 1 of `L2` are linear functions. Column 0
! equals 1 at the end -1 and column 1 equals 1 at the end +1. They
! select the facet.
!
! The order is `n1` along the x axis and `n2` along the z axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions, with the polynomial of
! `x` as the outer index. The first group belongs to the facet
! `y = -1`. The second group belongs to the facet `y = 1`.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
!
! See also: [[xzFacetBasis_Hexahedron1]]

INTERFACE xzFacetBasis_Hexahedron
  MODULE PURE FUNCTION xzFacetBasis_Hexahedron2( &
    n1, n2, L1, L2, L3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    !! `L1` needs columns up to `n1` and `L3` up to `n2`.
    REAL(DFP) :: ans(SIZE(L1, 1), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION xzFacetBasis_Hexahedron2
END INTERFACE xzFacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                           xzFacetBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on the two facets
!   normal to the y axis, from Lobatto polynomials and their derivatives.
!
! Computes the gradient of the functions of [[xzFacetBasis_Hexahedron2]]
! at the points. The functions and their order are the same.
!
! The order is `n1` along the x axis and `n2` along the z axis. Each
! facet has `(n1 - 1) * (n2 - 1)` functions. The first group belongs to
! the facet `y = -1`. The second group belongs to the facet `y = 1`. The
! value `ans(i, j, k)` is the derivative of function `j` at point `i`
! with respect to the coordinate `k`. Here 1, 2 and 3 mean x, y and z.
!
! @note
! The result has `2 * (n1 - 1) * (n2 - 1)` columns, so each order must
! be at least 1. An order of 1 adds no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the gradient values, size (points, functions, 3)
!
! See also: [[xzFacetBasis_Hexahedron2]]

INTERFACE xzFacetBasisGradient_Hexahedron
  MODULE PURE FUNCTION xzFacetBasisGradient_Hexahedron2( &
    n1, n2, L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! `L1` needs columns up to `n1` and `L3` up to `n2`. Columns 0 and 1
    !! of `L2` are the linear functions that select the facet.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials in x, y and z direction.
    !! They have the same layout as `L1`, `L2` and `L3`.
    REAL(DFP) :: ans(SIZE(L1, 1), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B, 3_I4B)
    !! gradient values, `ans(i, j, k)` is the derivative of function `j`
    !! at point `i` with respect to the coordinate `k`
  END FUNCTION xzFacetBasisGradient_Hexahedron2
END INTERFACE xzFacetBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                    xzFacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on a pair of opposite facets,
!   chosen by two axes, evaluated at points.
!
! Evaluates the facet basis functions at the points
! `(x(i), y(i), z(i))`. The axes `dim1` and `dim2` select the facet pair.
! The two facets lie in the plane of these axes, so they are normal to
! the third axis.
!
! 1. `dim1` and `dim2` are 1 and 2: calls [[xyFacetBasis_Hexahedron1]].
! 2. `dim1` and `dim2` are 1 and 3: calls [[xzFacetBasis_Hexahedron1]].
! 3. `dim1` and `dim2` are 2 and 3: calls [[yzFacetBasis_Hexahedron1]].
!
! The order `n1` belongs to `dim1` and `n2` to `dim2`.
! Each facet has `(n1 - 1) * (n2 - 1)` functions.
! The first group belongs to the facet at -1.
! The second group belongs to the facet at +1.
! Within a group, the polynomial of the lower axis is the outer index.
! This does not depend on the order of `dim1` and `dim2`.
!
! If `dim1` and `dim2` are equal or outside 1 to 3, no facet matches.
! Then `ans` is zero.
!
! Changes:
!   - 2026-12-10: `n1` belongs to `dim1`. Before, it always belonged to
!     the lower axis. `ans` is zero if no facet matches.
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_2.F90)
!
! See also: [[FacetBasis_Hexahedron2]]

INTERFACE FacetBasis_Hexahedron
  MODULE PURE FUNCTION FacetBasis_Hexahedron1( &
    n1, n2, x, y, z, dim1, dim2) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the axis `dim1`, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the axis `dim2`, it should be at least 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    INTEGER(I4B), INTENT(IN) :: dim1
    !! first axis in the facet plane, 1, 2 or 3 for x, y or z
    INTEGER(I4B), INTENT(IN) :: dim2
    !! second axis in the facet plane, 1, 2 or 3, different from `dim1`
    REAL(DFP) :: ans(SIZE(x), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION FacetBasis_Hexahedron1
END INTERFACE FacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                      FacetBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions on a pair of opposite facets,
!   chosen by two axes, from Lobatto polynomials evaluated at the points.
!
! Builds the facet basis functions from Lobatto polynomials that are
! already evaluated. The axes `dim1` and `dim2` select the facet pair.
! The two facets lie in the plane of these axes, so they are normal to
! the third axis.
!
! 1. `dim1` and `dim2` are 1 and 2: calls [[xyFacetBasis_Hexahedron2]].
! 2. `dim1` and `dim2` are 1 and 3: calls [[xzFacetBasis_Hexahedron2]].
! 3. `dim1` and `dim2` are 2 and 3: calls [[yzFacetBasis_Hexahedron2]].
!
! The order `n1` belongs to `dim1` and `n2` to `dim2`.
! Each facet has `(n1 - 1) * (n2 - 1)` functions.
! The first group belongs to the facet at -1.
! The second group belongs to the facet at +1.
! Within a group, the polynomial of the lower axis is the outer index.
! This does not depend on the order of `dim1` and `dim2`.
!
! If `dim1` and `dim2` are equal or outside 1 to 3, no facet matches.
! Then `ans` is zero.
!
! Changes:
!   - 2026-12-10: `n1` belongs to `dim1`. Before, it always belonged to
!     the lower axis. `ans` is zero if no facet matches.
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/FacetBasis_Hexahedron_test_2.F90)
!
! See also: [[FacetBasis_Hexahedron1]], [[FacetBasisGradient_Hexahedron2]]

INTERFACE FacetBasis_Hexahedron
  MODULE PURE FUNCTION FacetBasis_Hexahedron2( &
    n1, n2, L1, L2, L3, dim1, dim2) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the axis `dim1`, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the axis `dim2`, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    !! The two columns 0 and 1 of the array normal to the facets are the
    !! linear functions. The array of the axis `dim1` needs columns up to
    !! `n1`, the array of the axis `dim2` up to `n2`.
    INTEGER(I4B), INTENT(IN) :: dim1
    !! first axis in the facet plane, 1, 2 or 3 for x, y or z
    INTEGER(I4B), INTENT(IN) :: dim2
    !! second axis in the facet plane, 1, 2 or 3, different from `dim1`
    REAL(DFP) :: ans(SIZE(L1, 1), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B)
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION FacetBasis_Hexahedron2
END INTERFACE FacetBasis_Hexahedron

!----------------------------------------------------------------------------
!                                             FacetBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions on a pair of
!   opposite facets, chosen by two axes.
!
! Computes the gradient of the functions of [[FacetBasis_Hexahedron2]].
! The axes `dim1` and `dim2` select the facet pair. The two facets lie
! in the plane of these axes, so they are normal to the third axis.
!
! 1. Axes 1 and 2: calls [[xyFacetBasisGradient_Hexahedron2]].
! 2. Axes 1 and 3: calls [[xzFacetBasisGradient_Hexahedron2]].
! 3. Axes 2 and 3: calls [[yzFacetBasisGradient_Hexahedron2]].
!
! The order `n1` belongs to `dim1` and `n2` to `dim2`. The value
! `ans(i, j, k)` is the derivative of function `j` at point `i` with
! respect to the coordinate `k`. Here 1, 2 and 3 mean x, y and z.
!
! If `dim1` and `dim2` are equal or outside 1 to 3, no facet matches.
! Then `ans` is zero.
!
! Changes:
!   - 2026-12-10: `n1` belongs to `dim1`. Before, it always belonged to
!     the lower axis. `ans` is zero if no facet matches.
!
! Returns:
!   ans : REAL(DFP) - the gradient values, size (points, functions, 3)
!
! See also: [[FacetBasis_Hexahedron2]]

INTERFACE FacetBasisGradient_Hexahedron
  MODULE PURE FUNCTION FacetBasisGradient_Hexahedron2( &
    n1, n2, L1, L2, L3, dL1, dL2, dL3, dim1, dim2) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the axis `dim1`, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the axis `dim2`, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    !! The two columns 0 and 1 of the array normal to the facets are the
    !! linear functions. The array of the axis `dim1` needs columns up to
    !! `n1`, the array of the axis `dim2` up to `n2`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials in x, y and z direction.
    !! They have the same layout as `L1`, `L2` and `L3`.
    INTEGER(I4B), INTENT(IN) :: dim1
    !! first axis in the facet plane, 1, 2 or 3 for x, y or z
    INTEGER(I4B), INTENT(IN) :: dim2
    !! second axis in the facet plane, 1, 2 or 3, different from `dim1`
    REAL(DFP) :: ans(SIZE(L1, 1), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * 2_I4B, 3)
    !! gradient values, `ans(i, j, k)` is the derivative of function `j`
    !! at point `i` with respect to the coordinate `k`
  END FUNCTION FacetBasisGradient_Hexahedron2
END INTERFACE FacetBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                                       CellBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions inside the cell, evaluated at
!   points.
!
! Evaluates the cell (bubble) basis functions at the points
! `(x(i), y(i), z(i))`. Each function is the product of a Lobatto
! polynomial in `x`, one in `y` and one in `z`. Each factor has a degree
! of at least 2, so the function vanishes on all six facets.
!
! The orders are `n1`, `n2` and `n3` along the x, y and z axes. The
! number of functions is `(n1 - 1) * (n2 - 1) * (n3 - 1)`. The polynomial
! of `x` is the outer index and the polynomial of `z` is the inner index.
!
! @note
! Each order must be at least 1. An order of 1 gives no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/CellBasis_Hexahedron_test_1.F90)
!
! See also: [[CellBasis_Hexahedron2]], [[CellBasisGradient_Hexahedron2]]

INTERFACE CellBasis_Hexahedron
  MODULE PURE FUNCTION CellBasis_Hexahedron1( &
    n1, n2, n3, x, y, z) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the y axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n3
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: x(:), y(:), z(:)
    !! x, y and z coordinates of the points, in the range [-1, 1].
    !! The three arrays must have the same size.
    REAL(DFP) :: ans(SIZE(x), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * (n3 - 1_I4B))
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION CellBasis_Hexahedron1
END INTERFACE CellBasis_Hexahedron

!----------------------------------------------------------------------------
!                                                      CellBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the basis functions inside the cell, from Lobatto
!   polynomials evaluated at the points.
!
! Builds the cell (bubble) basis functions from Lobatto polynomials that
! are already evaluated. Row `i` of `L1`, `L2` and `L3` belongs to the
! point `i`. Each function is the product of one polynomial from each
! array, with a degree of at least 2. It vanishes on all six facets.
!
! The orders are `n1`, `n2` and `n3` along the x, y and z axes. The
! number of functions is `(n1 - 1) * (n2 - 1) * (n3 - 1)`. The polynomial
! of `x` is the outer index and the polynomial of `z` is the inner index.
!
! @note
! Each order must be at least 1. An order of 1 gives no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the basis values, size (points, functions)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/CellBasis_Hexahedron_test_1.F90)
!
! See also: [[CellBasis_Hexahedron1]], [[CellBasisGradient_Hexahedron2]]

INTERFACE CellBasis_Hexahedron
  MODULE PURE FUNCTION CellBasis_Hexahedron2( &
    n1, n2, n3, L1, L2, L3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the y axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n3
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! Row `i` is point `i`, column `k` is the polynomial of degree `k`.
    !! `L1` needs columns up to `n1`, `L2` up to `n2` and `L3` up to `n3`.
    REAL(DFP) :: ans(SIZE(L1, 1), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * (n3 - 1_I4B))
    !! basis values, `ans(i, j)` is function `j` at point `i`
  END FUNCTION CellBasis_Hexahedron2
END INTERFACE CellBasis_Hexahedron

!----------------------------------------------------------------------------
!                                               CellBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-28
! summary: Returns the gradient of the basis functions inside the cell,
!   from Lobatto polynomials and their derivatives.
!
! Computes the gradient of the functions of [[CellBasis_Hexahedron2]]
! at the points. The functions and their order are the same.
!
! The orders are `n1`, `n2` and `n3` along the x, y and z axes. The
! number of functions is `(n1 - 1) * (n2 - 1) * (n3 - 1)`. The derivative
! of each Lobatto polynomial comes from `dL1`, `dL2` and `dL3`.
!
! The value `ans(i, j, k)` is the derivative of function `j` at point `i`
! with respect to the coordinate `k`. Here 1, 2 and 3 mean x, y and z.
!
! @note
! Each order must be at least 1. An order of 1 gives no function.
! @endnote
!
! Returns:
!   ans : REAL(DFP) - the gradient values, size (points, functions, 3)
!
! See also: [[CellBasis_Hexahedron2]]

INTERFACE CellBasisGradient_Hexahedron
  MODULE PURE FUNCTION CellBasisGradient_Hexahedron2( &
    n1, n2, n3, L1, L2, L3, dL1, dL2, dL3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: n1
    !! order along the x axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n2
    !! order along the y axis, it should be at least 1
    INTEGER(I4B), INTENT(IN) :: n3
    !! order along the z axis, it should be at least 1
    REAL(DFP), INTENT(IN) :: L1(1:, 0:), L2(1:, 0:), L3(1:, 0:)
    !! Lobatto polynomials in x, y and z direction.
    !! `L1` needs columns up to `n1`, `L2` up to `n2` and `L3` up to `n3`.
    REAL(DFP), INTENT(IN) :: dL1(1:, 0:), dL2(1:, 0:), dL3(1:, 0:)
    !! derivatives of the Lobatto polynomials in x, y and z direction.
    !! They have the same layout as `L1`, `L2` and `L3`.
    REAL(DFP) :: ans(SIZE(L1, 1), &
                     (n1 - 1_I4B) * (n2 - 1_I4B) * (n3 - 1_I4B), 3)
    !! gradient values, `ans(i, j, k)` is the derivative of function `j`
    !! at point `i` with respect to the coordinate `k`
  END FUNCTION CellBasisGradient_Hexahedron2
END INTERFACE CellBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                               HeirarchicalBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns the hierarchical basis on the biunit hexahedron, with
!   an order for each edge, facet and the cell.
!
! Evaluates the hierarchical basis functions at the points `xij`. Each
! edge, each facet and the cell has its own order.
!
! The columns of `ans` hold these functions, in this order.
!
! 1. The 8 vertex functions.
! 2. The edge functions, edge by edge in the order of
!    [[EdgeConnectivity_Hexahedron]]. Each edge runs from its first to
!    its second vertex.
! 3. The facet functions, facet by facet in the order of
!    [[FacetConnectivity_Hexahedron]]. On a facet with vertices
!    (v1, v2, v3, v4) the functions are L_k1(s) L_k2(t), where s runs
!    from v1 to v2 and t from v1 to v4; k2 runs fastest.
! 4. The cell functions.
!
! With `edgeOrient` and `faceOrient` from the mesh, neighbouring elements
! give the same functions on a shared edge or facet.
!
! Row `i` of `ans` belongs to the point `xij(:, i)`.
!
! An order of 1 gives no function for that edge or facet. The pair
! `(pxy1, pxy2)` holds the orders along x and y on the two xy facets.
! The pairs `(pxz1, pxz2)` and `(pyz1, pyz2)` follow the same rule.
! `px1..px4` are the orders of the edges along x at (y, z) = (-1,-1),
! (1,-1), (-1,1), (1,1); `py1..py4` and `pz1..pz4` follow the same
! pattern.
!
! Changes:
!   - 2026-12-17: edges and facets follow the mesh order; optional
!     `edgeOrient` and `faceOrient` (#1177)
!
! Formula:
!   $$ ncol = 8 + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!   $$ + 2(p_{xy1}-1)(p_{xy2}-1) + 2(p_{xz1}-1)(p_{xz2}-1) $$
!   $$ + 2(p_{yz1}-1)(p_{yz2}-1) $$
!   $$ + \sum_{i=1}^{4} (p_{xi}-1) + \sum_{i=1}^{4} (p_{yi}-1)
!      + \sum_{i=1}^{4} (p_{zi}-1) $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasis_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/HeirarchicalBasis_Hexahedron_test_2.F90)
!   shared edge and facet agree for all 48 numberings
!
! See also: [[HeirarchicalBasis_Hexahedron1_]],
! [[HeirarchicalBasis_Hexahedron2]],
! [[HeirarchicalBasis_Hexahedron3]]

INTERFACE HeirarchicalBasis_Hexahedron
  MODULE PURE FUNCTION HeirarchicalBasis_Hexahedron1( &
    pb1, pb2, pb3, pxy1, pxy2, pxz1, pxz2, pyz1, pyz2, px1, px2, px3, px4, &
    py1, py2, py3, py4, pz1, pz2, pz3, pz4, xij, edgeOrient, faceOrient) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pb1, pb2, pb3
    !! order of interpolation inside the cell in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: pxy1, pxy2
    !! orders along x and y on the two facets parallel to the xy plane
    INTEGER(I4B), INTENT(IN) :: pxz1, pxz2
    !! orders along x and z on the two facets parallel to the xz plane
    INTEGER(I4B), INTENT(IN) :: pyz1, pyz2
    !! orders along y and z on the two facets parallel to the yz plane
    INTEGER(I4B), INTENT(IN) :: px1, px2, px3, px4
    !! orders of the four edges parallel to the x axis
    INTEGER(I4B), INTENT(IN) :: py1, py2, py3, py4
    !! orders of the four edges parallel to the y axis
    INTEGER(I4B), INTENT(IN) :: pz1, pz2, pz3, pz4
    !! orders of the four edges parallel to the z axis
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP) :: ans( &
                 SIZE(xij, 2), 8_I4B &
                 + (pb1 - 1_I4B) * (pb2 - 1_I4B) * (pb3 - 1_I4B) &
                 + (pxy1 - 1_I4B) * (pxy2 - 1_I4B) * 2_I4B &
                 + (pxz1 - 1_I4B) * (pxz2 - 1_I4B) * 2_I4B &
                 + (pyz1 - 1_I4B) * (pyz2 - 1_I4B) * 2_I4B &
                 + (px1 + px2 + px3 + px4 - 4_I4B) &
                 + (py1 + py2 + py3 + py4 - 4_I4B) &
                 + (pz1 + pz2 + pz3 + pz4 - 4_I4B))
    !! basis values, row `i` belongs to the point `xij(:, i)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Mode k of an
    !! edge is multiplied by `edgeOrient(e)**k`. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`
    !! in the order of [[FacetConnectivity_Hexahedron]], as set by
    !! [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
  END FUNCTION HeirarchicalBasis_Hexahedron1
END INTERFACE HeirarchicalBasis_Hexahedron

!----------------------------------------------------------------------------
!                                               HeirarchicalBasis_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Computes the hierarchical basis on the biunit hexahedron into
!   an existing array, with an order for each edge, facet and the cell.
!
! Does the same as [[HeirarchicalBasis_Hexahedron1]], but writes the
! result into `ans`. The caller must size `ans` to hold all functions.
!
! The routine sets `nrow` and `ncol` to the part of `ans` that it fills.
! Row `i` belongs to the point `xij(:, i)`. The columns are the vertex,
! edge, facet and cell functions, in this order.
!
! Formula:
!   $$ nrow = \mathrm{SIZE}(xij, 2) $$
!   $$ ncol = 8 + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!   $$ + 2(p_{xy1}-1)(p_{xy2}-1) + 2(p_{xz1}-1)(p_{xz2}-1) $$
!   $$ + 2(p_{yz1}-1)(p_{yz2}-1) $$
!   $$ + \sum_{i=1}^{4} (p_{xi}-1) + \sum_{i=1}^{4} (p_{yi}-1)
!      + \sum_{i=1}^{4} (p_{zi}-1) $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasis_Hexahedron_test_1.F90)
!
! See also: [[HeirarchicalBasis_Hexahedron1]]

INTERFACE HeirarchicalBasis_Hexahedron_
  MODULE PURE SUBROUTINE HeirarchicalBasis_Hexahedron1_( &
    pb1, pb2, pb3, pxy1, pxy2, pxz1, pxz2, pyz1, pyz2, px1, px2, px3, px4, &
    py1, py2, py3, py4, pz1, pz2, pz3, pz4, xij, ans, nrow, ncol, &
    edgeOrient, faceOrient)
    INTEGER(I4B), INTENT(IN) :: pb1, pb2, pb3
    !! order of interpolation inside the cell in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: pxy1, pxy2
    !! orders along x and y on the two facets parallel to the xy plane
    INTEGER(I4B), INTENT(IN) :: pxz1, pxz2
    !! orders along x and z on the two facets parallel to the xz plane
    INTEGER(I4B), INTENT(IN) :: pyz1, pyz2
    !! orders along y and z on the two facets parallel to the yz plane
    INTEGER(I4B), INTENT(IN) :: px1, px2, px3, px4
    !! orders of the four edges parallel to the x axis
    INTEGER(I4B), INTENT(IN) :: py1, py2, py3, py4
    !! orders of the four edges parallel to the y axis
    INTEGER(I4B), INTENT(IN) :: pz1, pz2, pz3, pz4
    !! orders of the four edges parallel to the z axis
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! basis values, at least (SIZE(xij, 2), ncol)
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Mode k of an
    !! edge is multiplied by `edgeOrient(e)**k`. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`
    !! in the order of [[FacetConnectivity_Hexahedron]], as set by
    !! [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
  END SUBROUTINE HeirarchicalBasis_Hexahedron1_
END INTERFACE HeirarchicalBasis_Hexahedron_

!----------------------------------------------------------------------------
!                                               HeirarchicalBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns the hierarchical basis on the biunit hexahedron, with
!   one order per direction.
!
! Evaluates the hierarchical basis functions at the points `xij`. The
! orders are `p`, `q` and `r` along the x, y and z axes. All edges and
! facets use the order of the axes they span.
!
! The columns of `ans` hold these functions, in this order.
!
! 1. The 8 vertex functions.
! 2. The edge functions, edge by edge in the order of
!    [[EdgeConnectivity_Hexahedron]]. Each edge runs from its first to
!    its second vertex.
! 3. The facet functions, facet by facet in the order of
!    [[FacetConnectivity_Hexahedron]]. On a facet with vertices
!    (v1, v2, v3, v4) the functions are L_k1(s) L_k2(t), where s runs
!    from v1 to v2 and t from v1 to v4; k2 runs fastest.
! 4. The cell functions.
!
! With `edgeOrient` and `faceOrient` from the mesh, neighbouring elements
! give the same functions on a shared edge or facet.
!
! Row `i` of `ans` belongs to the point `xij(:, i)`.
!
! Formula:
!   $$ ncol = 8 + (p-1)(q-1)(r-1) + 2(p-1)(q-1) + 2(p-1)(r-1)
!      + 2(q-1)(r-1) + 4p + 4q + 4r - 12 $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasis_Hexahedron_test_1.F90)
!
! See also: [[HeirarchicalBasis_Hexahedron2_]],
! [[HeirarchicalBasis_Hexahedron1]]

INTERFACE HeirarchicalBasis_Hexahedron
  MODULE PURE FUNCTION HeirarchicalBasis_Hexahedron2(p, q, r, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! order of interpolation in the x, y and z directions
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP) :: ans(SIZE(xij, 2), 8_I4B &
                     + (p - 1_I4B) * (q - 1_I4B) * (r - 1_I4B) &
                     + (p - 1_I4B) * (q - 1_I4B) * 2_I4B &
                     + (p - 1_I4B) * (r - 1_I4B) * 2_I4B &
                     + (q - 1_I4B) * (r - 1_I4B) * 2_I4B &
                     + (4_I4B * p - 4_I4B) &
                     + (4_I4B * q - 4_I4B) &
                     + (4_I4B * r - 4_I4B))
    !! basis values, row `i` belongs to the point `xij(:, i)`
  END FUNCTION HeirarchicalBasis_Hexahedron2
END INTERFACE HeirarchicalBasis_Hexahedron

!----------------------------------------------------------------------------
!                                               HeirarchicalBasis_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Computes the hierarchical basis on the biunit hexahedron into
!   an existing array, with one order per direction.
!
! Does the same as [[HeirarchicalBasis_Hexahedron2]], but writes the
! result into `ans`. The caller must size `ans` to hold at least
! `nrow` rows and `ncol` columns.
!
! The routine sets `nrow` and `ncol` to the part of `ans` that it fills.
! Row `i` belongs to the point `xij(:, i)`. The columns are the vertex,
! edge, facet and cell functions, in this order.
!
! Formula:
!   $$ nrow = \mathrm{SIZE}(xij, 2) $$
!   $$ ncol = 8 + (p-1)(q-1)(r-1) + 2(p-1)(q-1) + 2(p-1)(r-1)
!      + 2(q-1)(r-1) + 4p + 4q + 4r - 12 $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasis_Hexahedron_test_1.F90)
!
! See also: [[HeirarchicalBasis_Hexahedron2]]

INTERFACE HeirarchicalBasis_Hexahedron_
  MODULE PURE SUBROUTINE HeirarchicalBasis_Hexahedron2_(p, q, r, xij, ans, &
                                                        nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! order of interpolation in the x, y and z directions
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! basis values, at least (SIZE(xij, 2), ncol)
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE HeirarchicalBasis_Hexahedron2_
END INTERFACE HeirarchicalBasis_Hexahedron_

!----------------------------------------------------------------------------
!                                               HeirarchicalBasis_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Returns the hierarchical basis on the biunit
!   hexahedron, with separate orders for each of the six facets.
!
! Does the same as [[HeirarchicalBasis_Hexahedron1]], but takes the
! orders as arrays. Opposite facets can have different orders. Use it
! when neighbouring cells have different orders.
!
! The functions come in this order: vertices, edges, facets, cell. An
! edge of order 1 adds no function. A facet adds none if one of its two
! orders is 1.
!
! Row `i` of `ans` belongs to the point `xij(:, i)`.
!
! Formula:
!   $$ ncol = 8 + \sum_{e=1}^{12} (p_e-1)
!      + \sum_{f=1}^{6} (p_{f1}-1)(p_{f2}-1) $$
!   $$ + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!
! Examples
!
! - [test 3](|base|Hexahedron/examples/HeirarchicalBasis_Hexahedron_test_3.F90)
!
! See also: [[HeirarchicalBasis_Hexahedron3_]],
! [[HeirarchicalBasis_Hexahedron1]]

INTERFACE HeirarchicalBasis_Hexahedron
  MODULE PURE FUNCTION HeirarchicalBasis_Hexahedron3( &
    cellOrder, faceOrder, edgeOrder, xij, edgeOrient, faceOrient) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: cellOrder(:)
    !! orders of the cell along x, y and z, size at least 3
    INTEGER(I4B), INTENT(IN) :: faceOrder(:, :)
    !! orders of the facets, at least 2 rows and 6 columns, in the order of
    !! [[FacetConnectivity_Hexahedron]]. For a facet (v1, v2, v3, v4),
    !! row 1 is the order from v1 to v2. Row 2 is the order from v1 to v4.
    !! The routine ignores any further rows.
    INTEGER(I4B), INTENT(IN) :: edgeOrder(:)
    !! orders of the edges, size at least 12, in the order of
    !! [[EdgeConnectivity_Hexahedron]]
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`,
    !! as set by [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! basis values, size (number of points, `ncol`)
  END FUNCTION HeirarchicalBasis_Hexahedron3
END INTERFACE HeirarchicalBasis_Hexahedron

!----------------------------------------------------------------------------
!                                              HeirarchicalBasis_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Computes the hierarchical basis on the biunit
!   hexahedron into an existing array, with separate orders for each of
!   the six facets.
!
! Does the same as [[HeirarchicalBasis_Hexahedron3]], but writes the
! result into `ans`. The caller must size `ans` to hold all functions.
!
! The routine sets `nrow` and `ncol` to the part of `ans` that it
! fills.
!
! Formula:
!   $$ ncol = 8 + \sum_{e=1}^{12} (p_e-1)
!      + \sum_{f=1}^{6} (p_{f1}-1)(p_{f2}-1) $$
!   $$ + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!
! Examples
!
! - [test 3](|base|Hexahedron/examples/HeirarchicalBasis_Hexahedron_test_3.F90)
!
! See also: [[HeirarchicalBasis_Hexahedron3]]

INTERFACE HeirarchicalBasis_Hexahedron_
  MODULE PURE SUBROUTINE HeirarchicalBasis_Hexahedron3_( &
    cellOrder, faceOrder, edgeOrder, xij, ans, nrow, ncol, &
    edgeOrient, faceOrient)
    INTEGER(I4B), INTENT(IN) :: cellOrder(:)
    !! orders of the cell along x, y and z, size at least 3
    INTEGER(I4B), INTENT(IN) :: faceOrder(:, :)
    !! orders of the facets, at least 2 rows and 6 columns, in the order of
    !! [[FacetConnectivity_Hexahedron]]. For a facet (v1, v2, v3, v4),
    !! row 1 is the order from v1 to v2. Row 2 is the order from v1 to v4.
    !! The routine ignores any further rows.
    INTEGER(I4B), INTENT(IN) :: edgeOrder(:)
    !! orders of the edges, size at least 12, in the order of
    !! [[EdgeConnectivity_Hexahedron]]
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! basis values, at least (SIZE(xij, 2), ncol)
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`,
    !! as set by [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
  END SUBROUTINE HeirarchicalBasis_Hexahedron3_
END INTERFACE HeirarchicalBasis_Hexahedron_

!----------------------------------------------------------------------------
!                                                 QuadraturePoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Returns quadrature points and weights on a hexahedron, from
!   one order for all directions.
!
! Returns the points and weights of a tensor product rule. The rule uses
! the same `order` and `quadType` in the x, y and z directions. The
! number of points per direction follows from `order` and `quadType`.
!
! 1. If `xij` is present, the rule maps to the hexahedron with
!    the vertices `xij`.
! 2. Otherwise, if `refHexahedron` starts with `U` or `u`, the rule is
!    on the unit hexahedron.
! 3. Otherwise, the rule is on the biunit hexahedron.
!
! Each column of `ans` is one point. Rows 1 to 3 hold the x, y and z
! coordinates. Row 4 holds the weight. The z index runs fastest, then y,
! then x. For a mapped rule, the weights include the Jacobian of the
! mapping.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_2.F90)
!   with a hexahedron that is not a parallelepiped
!
! See also: [[QuadraturePoint_Hexahedron1_]],
! [[QuadraturePoint_Hexahedron2]], [[QuadraturePoint_Hexahedron3]]

INTERFACE QuadraturePoint_Hexahedron
  MODULE FUNCTION QuadraturePoint_Hexahedron1( &
    order, quadType, refHexahedron, xij, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand, the same in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type, used in all three directions
    !! GaussLegendre ! GaussLegendreLobatto ! GaussLegendreRadauLeft
    !! GaussLegendreRadauRight ! GaussChebyshev1 ! GaussChebyshev1Lobatto
    !! GaussChebyshev1RadauLeft ! GaussChebyshev1RadauRight
    !! GaussUltraspherical ! GaussUltrasphericalLobatto
    !! GaussUltrasphericalRadauLeft ! GaussUltrasphericalRadauRight
    !! GaussJacobi ! GaussJacobiLobatto ! GaussJacobiRadauLeft
    !! GaussJacobiRadauRight
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points and weights, size (4, number of points)
  END FUNCTION QuadraturePoint_Hexahedron1
END INTERFACE QuadraturePoint_Hexahedron

!----------------------------------------------------------------------------
!                                                QuadraturePoint_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Computes quadrature points and weights on a hexahedron into an
!   existing array, from one order for all directions.
!
! Does the same as [[QuadraturePoint_Hexahedron1]], but writes the result
! into `ans`. The caller must size `ans` to hold all points.
!
! The routine sets `nrow` and `ncol` to the part of `ans` that it fills.
! Each column is one point. Rows 1 to 3 hold the coordinates. Row 4
! holds the weight.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
!
! See also: [[QuadraturePoint_Hexahedron1]]

INTERFACE QuadraturePoint_Hexahedron_
  MODULE SUBROUTINE QuadraturePoint_Hexahedron1_( &
    order, quadType, refHexahedron, xij, alpha, beta, lambda, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the integrand, the same in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type, used in all three directions
    !! GaussLegendre ! GaussLegendreLobatto ! GaussLegendreRadauLeft
    !! GaussLegendreRadauRight ! GaussChebyshev1 ! GaussChebyshev1Lobatto
    !! GaussChebyshev1RadauLeft ! GaussChebyshev1RadauRight
    !! GaussUltraspherical ! GaussUltrasphericalLobatto
    !! GaussUltrasphericalRadauLeft ! GaussUltrasphericalRadauRight
    !! GaussJacobi ! GaussJacobiLobatto ! GaussJacobiRadauLeft
    !! GaussJacobiRadauRight
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points and weights, at least 4 rows
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Hexahedron1_
END INTERFACE QuadraturePoint_Hexahedron_

!----------------------------------------------------------------------------
!                                                QuadraturePoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Returns quadrature points and weights on a hexahedron, with a
!   different order and rule in each direction.
!
! Returns the points and weights of a tensor product rule. The orders
! `p`, `q` and `r` and the rules `quadType1`, `quadType2` and
! `quadType3` belong to the x, y and z directions. The number of points
! in each direction follows from its order and rule.
!
! 1. If `xij` is present, the rule maps to the hexahedron with
!    the vertices `xij`.
! 2. Otherwise, if `refHexahedron` starts with `U` or `u`, the rule is
!    on the unit hexahedron.
! 3. Otherwise, the rule is on the biunit hexahedron.
!
! Each column of `ans` is one point. Rows 1 to 3 hold the x, y and z
! coordinates. Row 4 holds the weight. The z index runs fastest, then y,
! then x. For a mapped rule, the weights include the Jacobian of the
! mapping.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
!
! See also: [[QuadraturePoint_Hexahedron2_]],
! [[QuadraturePoint_Hexahedron1]], [[QuadraturePoint_Hexahedron3]]

INTERFACE QuadraturePoint_Hexahedron
  MODULE FUNCTION QuadraturePoint_Hexahedron2( &
    p, q, r, quadType1, quadType2, quadType3, refHexahedron, xij, alpha1, &
    beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the integrand in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the integrand in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2, quadType3
    !! quadrature point types in the x, y and z directions, in this order
    !! Equidistance ! GaussLegendre ! GaussLegendreLobatto
    !! GaussLegendreRadauLeft ! GaussLegendreRadauRight ! GaussChebyshev1
    !! GaussChebyshev1Lobatto ! GaussChebyshev1RadauLeft
    !! GaussChebyshev1RadauRight ! GaussUltraspherical
    !! GaussUltrasphericalLobatto ! GaussUltrasphericalRadauLeft
    !! GaussUltrasphericalRadauRight ! GaussJacobi
    !! GaussJacobiLobatto ! GaussJacobiRadauLeft ! GaussJacobiRadauRight
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and Ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and Ultraspherical parameters in the y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and Ultraspherical parameters in the z direction
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points and weights, size (4, number of points)
  END FUNCTION QuadraturePoint_Hexahedron2
END INTERFACE QuadraturePoint_Hexahedron

!----------------------------------------------------------------------------
!                                                QuadraturePoint_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Computes quadrature points and weights on a hexahedron into an
!   existing array, with a different order and rule in each direction.
!
! Does the same as [[QuadraturePoint_Hexahedron2]], but writes the result
! into `ans`. The number of points per direction follows from its order
! and rule. The caller must size `ans` to hold all points.
!
! The routine sets `nrow` and `ncol` to the part of `ans` that it fills.
! Each column is one point. Rows 1 to 3 hold the coordinates. Row 4
! holds the weight.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
!
! See also: [[QuadraturePoint_Hexahedron2]]

INTERFACE QuadraturePoint_Hexahedron_
  MODULE SUBROUTINE QuadraturePoint_Hexahedron2_( &
    p, q, r, quadType1, quadType2, quadType3, refHexahedron, xij, alpha1, &
    beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3, ans, &
    nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: p
    !! order of the integrand in the x direction
    INTEGER(I4B), INTENT(IN) :: q
    !! order of the integrand in the y direction
    INTEGER(I4B), INTENT(IN) :: r
    !! order of the integrand in the z direction
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2, quadType3
    !! quadrature point types in the x, y and z directions, in this order
    !! Equidistance ! GaussLegendre ! GaussLegendreLobatto
    !! GaussLegendreRadauLeft ! GaussLegendreRadauRight ! GaussChebyshev1
    !! GaussChebyshev1Lobatto ! GaussChebyshev1RadauLeft
    !! GaussChebyshev1RadauRight ! GaussUltraspherical
    !! GaussUltrasphericalLobatto ! GaussUltrasphericalRadauLeft
    !! GaussUltrasphericalRadauRight ! GaussJacobi
    !! GaussJacobiLobatto ! GaussJacobiRadauLeft ! GaussJacobiRadauRight
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and Ultraspherical parameters in the x direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and Ultraspherical parameters in the y direction
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and Ultraspherical parameters in the z direction
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points and weights, at least 4 rows
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Hexahedron2_
END INTERFACE QuadraturePoint_Hexahedron_

!----------------------------------------------------------------------------
!                                                 QuadraturePoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Returns quadrature points and weights on a hexahedron, from
!   the number of points per direction.
!
! Returns the points and weights of a tensor product rule. The same
! rule, with `nips(1)` points, applies in the x, y and z directions.
! The result has `nips(1)**3` points.
!
! 1. If `xij` is present, the rule maps to the hexahedron with
!    the vertices `xij`.
! 2. Otherwise, if `refHexahedron` starts with `U` or `u`, the rule is
!    on the unit hexahedron.
! 3. Otherwise, the rule is on the biunit hexahedron.
!
! Each column of `ans` is one point. Rows 1 to 3 hold the x, y and z
! coordinates. Row 4 holds the weight. The z index runs fastest, then y,
! then x. For a mapped rule, the weights include the Jacobian of the
! mapping.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
!
! See also: [[QuadraturePoint_Hexahedron3_]],
! [[QuadraturePoint_Hexahedron1]], [[QuadraturePoint_Hexahedron2]]

INTERFACE QuadraturePoint_Hexahedron
  MODULE FUNCTION QuadraturePoint_Hexahedron3( &
    nips, quadType, refHexahedron, xij, alpha, beta, lambda) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of points in each direction, one value
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type, used in all three directions
    !! GaussLegendre ! GaussLegendreLobatto ! GaussLegendreRadauLeft
    !! GaussLegendreRadauRight ! GaussChebyshev1 ! GaussChebyshev1Lobatto
    !! GaussChebyshev1RadauLeft ! GaussChebyshev1RadauRight
    !! GaussUltraspherical ! GaussUltrasphericalLobatto
    !! GaussUltrasphericalRadauLeft ! GaussUltrasphericalRadauRight
    !! GaussJacobi ! GaussJacobiLobatto ! GaussJacobiRadauLeft
    !! GaussJacobiRadauRight
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points and weights, size (4, nips(1)**3)
  END FUNCTION QuadraturePoint_Hexahedron3
END INTERFACE QuadraturePoint_Hexahedron

!----------------------------------------------------------------------------
!                                                QuadraturePoint_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Computes quadrature points and weights on a hexahedron into an
!   existing array, from the number of points per direction.
!
! Does the same as [[QuadraturePoint_Hexahedron3]], but writes the result
! into `ans`. The caller must size `ans` to hold at least
! `4` rows and `nips(1)**3` columns.
!
! The routine sets `nrow` and `ncol` to the part of `ans` that it fills.
! Each column is one point. Rows 1 to 3 hold the coordinates. Row 4
! holds the weight.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
!
! See also: [[QuadraturePoint_Hexahedron3]]

INTERFACE QuadraturePoint_Hexahedron_
  MODULE SUBROUTINE QuadraturePoint_Hexahedron3_( &
    nips, quadType, refHexahedron, xij, alpha, beta, lambda, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: nips(1)
    !! number of points in each direction, one value
    INTEGER(I4B), INTENT(IN) :: quadType
    !! quadrature point type, used in all three directions
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points and weights, at least (4, nips(1)**3)
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Hexahedron3_
END INTERFACE QuadraturePoint_Hexahedron_

!----------------------------------------------------------------------------
!                                                QuadraturePoint_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Returns quadrature points and weights on a hexahedron, from
!   the number of points and the rule in each direction.
!
! Returns the points and weights of a tensor product rule. The arrays
! `nipsx`, `nipsy` and `nipsz` give the number of points in the x, y and
! z directions. The rules `quadType1`, `quadType2` and `quadType3` give
! the point type in each direction.
!
! 1. If `xij` is present, the rule maps to the hexahedron with the
!    vertices `xij`.
! 2. Otherwise, if `refHexahedron` starts with `U` or `u`, the rule is
!    on the unit hexahedron.
! 3. Otherwise, the rule is on the biunit hexahedron.
!
! Each column of `ans` is one point. Rows 1 to 3 hold the x, y and z
! coordinates. Row 4 holds the weight. The z index runs fastest, then y,
! then x. For a mapped rule, the weights include the Jacobian of the
! mapping.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
!
! See also: [[QuadraturePoint_Hexahedron4_]]

INTERFACE QuadraturePoint_Hexahedron
  MODULE FUNCTION QuadraturePoint_Hexahedron4( &
    nipsx, nipsy, nipsz, quadType1, quadType2, quadType3, refHexahedron, &
    xij, alpha1, beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, &
    lambda3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of points in x direction, one value
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of points in y direction, one value
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of points in z direction, one value
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2, quadType3
    !! quadrature point type in x, y, and z direction
    !! Equidistance ! GaussLegendre ! GaussLegendreLobatto
    !! GaussLegendreRadauLeft ! GaussLegendreRadauRight
    !! GaussChebyshev1 ! GaussChebyshev1Lobatto
    !! GaussChebyshev1RadauLeft ! GaussChebyshev1RadauRight
    !! GaussUltraspherical ! GaussUltrasphericalLobatto
    !! GaussUltrasphericalRadauLeft ! GaussUltrasphericalRadauRight
    !! GaussJacobi ! GaussJacobiLobatto ! GaussJacobiRadauLeft
    !! GaussJacobiRadauRight
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and Ultraspherical parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and Ultraspherical parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and Ultraspherical parameter
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! quadrature points and weights, size (4, number of points)
  END FUNCTION QuadraturePoint_Hexahedron4
END INTERFACE QuadraturePoint_Hexahedron

!----------------------------------------------------------------------------
!                                                QuadraturePoint_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-19
! summary: Computes quadrature points and weights on a hexahedron into an
!   existing array, from the number of points and the rule in each
!   direction.
!
! Does the same as [[QuadraturePoint_Hexahedron4]], but writes the result
! into `ans`. The caller must size `ans` to hold all points.
!
! The routine sets `nrow` and `ncol` to the part of `ans` that it fills.
! Each column is one point. Rows 1 to 3 hold the coordinates. Row 4
! holds the weight.
!
! If `xij` is present, the points follow the trilinear map to `xij`. Each
! weight includes the Jacobian determinant of this map at its own point.
! The hexahedron need not be a parallelepiped.
!
! Changes:
!   - 2026-12-10: Uses the Jacobian at each point for the weights.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/QuadraturePoint_Hexahedron_test_2.F90)
!   with a hexahedron that is not a parallelepiped
!
! See also: [[QuadraturePoint_Hexahedron4]]

INTERFACE QuadraturePoint_Hexahedron_
  MODULE SUBROUTINE QuadraturePoint_Hexahedron4_( &
    nipsx, nipsy, nipsz, quadType1, quadType2, quadType3, refhexahedron, &
    xij, alpha1, beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, &
    lambda3, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: nipsx(1)
    !! number of points in x direction, one value
    INTEGER(I4B), INTENT(IN) :: nipsy(1)
    !! number of points in y direction, one value
    INTEGER(I4B), INTENT(IN) :: nipsz(1)
    !! number of points in z direction, one value
    INTEGER(I4B), INTENT(IN) :: quadType1, quadType2, quadType3
    !! quadrature point type in x, y, and z direction
    !! Equidistance ! GaussLegendre ! GaussLegendreLobatto
    !! GaussLegendreRadauLeft ! GaussLegendreRadauRight
    !! GaussChebyshev1 ! GaussChebyshev1Lobatto
    !! GaussChebyshev1RadauLeft ! GaussChebyshev1RadauRight
    !! GaussUltraspherical ! GaussUltrasphericalLobatto
    !! GaussUltrasphericalRadauLeft ! GaussUltrasphericalRadauRight
    !! GaussJacobi ! GaussJacobiLobatto ! GaussJacobiRadauLeft
    !! GaussJacobiRadauRight
    CHARACTER(*), INTENT(IN) :: refhexahedron
    !! reference hexahedron, `"UNIT"` or `"BIUNIT"`
    !! Ignored if `xij` is present.
    REAL(DFP), OPTIONAL, INTENT(IN) :: xij(:, :)
    !! the eight vertices of the hexahedron in xij format, size (3, 8)
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1, beta1, lambda1
    !! Jacobi and Ultraspherical parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2, beta2, lambda2
    !! Jacobi and Ultraspherical parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3, beta3, lambda3
    !! Jacobi and Ultraspherical parameter
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! quadrature points and weights, at least (4, nipsx(1) * nipsy(1) *
    !! nipsz(1))
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
  END SUBROUTINE QuadraturePoint_Hexahedron4_
END INTERFACE QuadraturePoint_Hexahedron_

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Evaluates all Lagrange polynomials of a hexahedron at one point
!
! Returns the value of every Lagrange polynomial at the point `x`.
! Each interpolation point in `xij` has one polynomial.
!
! The routine needs the coefficients of the polynomials.
!
! 1. If `coeff` is absent, the routine computes the coefficients
!    internally.
! 2. If `coeff` is present and `firstCall` is true, the routine
!    computes the coefficients and stores them in `coeff`.
! 3. If `coeff` is present and `firstCall` is false, the routine uses
!    the coefficients given in `coeff`.
!
! @note
! For repeated calls with the same `xij`, pass `coeff`. Set `firstCall`
! to `.FALSE.` after the first call to skip the recomputation.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeEvalAll_Hexahedron_test_1.F90)
!
! See also: [[LagrangeEvalAll_Hexahedron1_]],
! [[LagrangeEvalAll_Hexahedron2]]

INTERFACE LagrangeEvalAll_Hexahedron
  MODULE FUNCTION LagrangeEvalAll_Hexahedron1( &
    order, x, xij, coeff, firstCall, basisType, alpha, beta, lambda) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(3)
    !! point of evaluation
    !! x(1) is x coord
    !! x(2) is y coord
    !! x(3) is z coord
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points.
    !! `xij` has 3 rows.
    !! The number of columns equals the total degrees of freedom.
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficient of Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If `firstCall` is true, the routine computes `coeff` and returns it.
    !! If `firstCall` is false, the caller must give `coeff`, and the
    !! routine uses it.
    !! Default value of `firstCall` is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Monomials *Default
    !! Legendre
    !! Lobatto
    !! Chebyshev
    !! Jacobi
    !! Ultraspherical
    !! Heirarchical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP) :: ans(SIZE(xij, 2))
    !! values of the Lagrange polynomials at the point `x`
    !! `ans(i)` belongs to the interpolation point `xij(:, i)`
  END FUNCTION LagrangeEvalAll_Hexahedron1
END INTERFACE LagrangeEvalAll_Hexahedron

!----------------------------------------------------------------------------
!                                             LagrangeEvalAll_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Evaluates all Lagrange polynomials of a hexahedron at one point,
!   into an existing array.
!
! Does the same as [[LagrangeEvalAll_Hexahedron1]], but writes the values
! into `ans`. The caller must size `ans` to at least `SIZE(xij, 2)`.
! The routine sets `tsize` to the number of values it writes.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeEvalAll_Hexahedron_test_1.F90)
!
! See also: [[LagrangeEvalAll_Hexahedron1]]

INTERFACE LagrangeEvalAll_Hexahedron_
  MODULE SUBROUTINE LagrangeEvalAll_Hexahedron1_( &
    order, x, xij, ans, tsize, coeff, firstCall, basisType, alpha, &
    beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(3)
    !! point of evaluation
    !! x(1) is x coord
    !! x(2) is y coord
    !! x(3) is z coord
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points.
    !! `xij` has 3 rows.
    !! The number of columns equals the total degrees of freedom.
    REAL(DFP), INTENT(INOUT) :: ans(:)
    !! values of the Lagrange polynomials at the point `x`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of values written in `ans`, equal to `SIZE(xij, 2)`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficient of Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If `firstCall` is true, the routine computes `coeff` and returns it.
    !! If `firstCall` is false, the caller must give `coeff`, and the
    !! routine uses it.
    !! Default value of `firstCall` is true
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Monomials *Default
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
  END SUBROUTINE LagrangeEvalAll_Hexahedron1_
END INTERFACE LagrangeEvalAll_Hexahedron_

!----------------------------------------------------------------------------
!                                                LagrangeEvalAll_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Evaluates all Lagrange polynomials of a hexahedron at several
!   points
!
! Returns the value of every Lagrange polynomial at each column of `x`.
! Each interpolation point in `xij` has one polynomial.
!
! Entry `ans(j, i)` is the value of the `i`-th polynomial at the point
! `x(:, j)`. The `i`-th polynomial belongs to `xij(:, i)`.
!
! The handling of `coeff` and `firstCall` is the same as in
! [[LagrangeEvalAll_Hexahedron1]].
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeEvalAll_Hexahedron_test_1.F90)
!
! See also: [[LagrangeEvalAll_Hexahedron2_]]

INTERFACE LagrangeEvalAll_Hexahedron
  MODULE FUNCTION LagrangeEvalAll_Hexahedron2( &
    order, x, xij, coeff, firstCall, basisType, alpha, beta, lambda) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Point of evaluation
    !! x(1, :) is x coord
    !! x(2, :) is y coord
    !! x(3, :) is z coord
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! Coefficient of Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If `firstCall` is true, the routine computes `coeff`.
    !! If `firstCall` is false, the routine uses the given `coeff`.
    !! Default value of `firstCall` is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Monomials *Default
    !! Legendre
    !! Lobatto
    !! Chebyshev
    !! Jacobi
    !! Ultraspherical
    !! Heirarchical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2))
    !! values of the Lagrange polynomials at the points `x`
    !! The first index is the point, the second is the polynomial.
  END FUNCTION LagrangeEvalAll_Hexahedron2
END INTERFACE LagrangeEvalAll_Hexahedron

!----------------------------------------------------------------------------
!                                               LagrangeEvalAll_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Evaluates all Lagrange polynomials of a hexahedron at several
!   points, into an existing array.
!
! Does the same as [[LagrangeEvalAll_Hexahedron2]], but writes the values
! into `ans`. The caller must size `ans` to hold all values.
! The routine sets `nrow` and `ncol` to the part of `ans` that it fills.
!
! @note
! If `coeff` is present, it must have at least `SIZE(xij, 2)` rows and
! columns.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeEvalAll_Hexahedron_test_1.F90)
!
! See also: [[LagrangeEvalAll_Hexahedron2]]

INTERFACE LagrangeEvalAll_Hexahedron_
  MODULE SUBROUTINE LagrangeEvalAll_Hexahedron2_( &
    order, x, xij, ans, nrow, ncol, coeff, firstCall, basisType, alpha, &
    beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! Order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! Point of evaluation
    !! x(1, :) is x coord
    !! x(2, :) is y coord
    !! x(3, :) is z coord
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! Interpolation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! values of the Lagrange polynomials at the points `x`
    !! at least (SIZE(x, 2), SIZE(xij, 2))
    INTEGER(I4B), INTENT(OUT) :: nrow, ncol
    !! number of rows and columns written in `ans`
    !! `nrow = SIZE(x, 2)` and `ncol = SIZE(xij, 2)`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(:, :)
    !! coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! Coefficient of Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If `firstCall` is true, the routine computes `coeff`.
    !! If `firstCall` is false, the routine uses the given `coeff`.
    !! Default value of `firstCall` is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Monomials *Default
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
  END SUBROUTINE LagrangeEvalAll_Hexahedron2_
END INTERFACE LagrangeEvalAll_Hexahedron_

!----------------------------------------------------------------------------
!                                         LagrangeGradientEvalAll_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-06-23
! summary: Evaluates the gradient of all Lagrange polynomials of a
!   hexahedron at several points
!
! Returns the gradient of every Lagrange polynomial at each column of
! `x`. Each interpolation point in `xij` has one polynomial.
!
! Entry `ans(j, i, k)` is the derivative of the `i`-th polynomial with
! respect to the `k`-th coordinate, at the point `x(:, j)`.
!
! The handling of `coeff` and `firstCall` is the same as in
! [[LagrangeEvalAll_Hexahedron1]].
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeGradientEvalAll_Hexahedron_test_1.F90)
!
! See also: [[LagrangeGradientEvalAll_Hexahedron1_]]

INTERFACE LagrangeGradientEvalAll_Hexahedron
  MODULE FUNCTION LagrangeGradientEvalAll_Hexahedron1( &
    order, x, xij, coeff, firstCall, basisType, alpha, beta, lambda) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! point of evaluation in xij format
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficient of Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If `firstCall` is true, the routine computes `coeff`.
    !! If `firstCall` is false, the routine uses the given `coeff`.
    !! Default value of `firstCall` is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Monomial
    !! Jacobi
    !! Legendre
    !! Chebyshev
    !! Lobatto
    !! Ultraspherical
    !! Heirarchical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
    REAL(DFP) :: ans(SIZE(x, 2), SIZE(xij, 2), 3)
    !! gradients of the Lagrange polynomials at the points `x`
    !! The first index is the point of evaluation.
    !! The second index is the polynomial number.
    !! The third index is the coordinate direction of the derivative.
  END FUNCTION LagrangeGradientEvalAll_Hexahedron1
END INTERFACE LagrangeGradientEvalAll_Hexahedron

!----------------------------------------------------------------------------
!                                        LagrangeGradientEvalAll_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-06-23
! summary: Evaluates the gradient of all Lagrange polynomials of a
!   hexahedron at several points, into an existing array.
!
! Does the same as [[LagrangeGradientEvalAll_Hexahedron1]], but writes
! the values into `ans`. The caller must size `ans` to hold all values.
! The routine sets `dim1`, `dim2` and `dim3` to the part of `ans` that
! it fills.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/LagrangeGradientEvalAll_Hexahedron_test_1.F90)
!
! See also: [[LagrangeGradientEvalAll_Hexahedron1]]

INTERFACE LagrangeGradientEvalAll_Hexahedron_
  MODULE SUBROUTINE LagrangeGradientEvalAll_Hexahedron1_( &
    order, x, xij, ans, dim1, dim2, dim3, coeff, firstCall, basisType, &
    alpha, beta, lambda)
    INTEGER(I4B), INTENT(IN) :: order
    !! order of Lagrange polynomials
    REAL(DFP), INTENT(IN) :: x(:, :)
    !! point of evaluation in xij format
    REAL(DFP), INTENT(INOUT) :: xij(:, :)
    !! interpolation points
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradients of the Lagrange polynomials at the points `x`
    !! The first index is the point of evaluation.
    !! The second index is the polynomial number.
    !! The third index is the coordinate direction of the derivative.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of entries written along each index of `ans`
    !! `dim1 = SIZE(x, 2)`, `dim2 = SIZE(xij, 2)` and `dim3 = 3`
    REAL(DFP), OPTIONAL, INTENT(INOUT) :: coeff(SIZE(xij, 2), SIZE(xij, 2))
    !! coefficient of Lagrange polynomials
    LOGICAL(LGT), OPTIONAL, INTENT(IN) :: firstCall
    !! If `firstCall` is true, the routine computes `coeff`.
    !! If `firstCall` is false, the routine uses the given `coeff`.
    !! Default value of `firstCall` is true.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: basisType
    !! Monomial, Jacobi, Legendre, Chebyshev, Lobatto, Ultraspherical or
    !! Heirarchical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta
    !! Jacobi polynomial parameter
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda
    !! Ultraspherical parameter
  END SUBROUTINE LagrangeGradientEvalAll_Hexahedron1_
END INTERFACE LagrangeGradientEvalAll_Hexahedron_

!----------------------------------------------------------------------------
!                                        TensorProdBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-27
! summary: Evaluates the gradient of all tensor product basis functions on
!   the biunit hexahedron
!
! Returns the gradient of the tensor product basis at each point of `xij`.
! The basis is the product of one-dimensional bases of order `p`, `q` and
! `r` in the x1, x2 and x3 directions. It has `(p + 1) * (q + 1) * (r + 1)`
! functions.
!
! Entry `ans(j, m, k)` is the derivative of the `m`-th function with
! respect to the `k`-th coordinate, at the point `xij(:, j)`. The x1 index
! runs fastest in `m`, then x2, then x3.
!
! @note
! The points in `xij` must lie in the biunit hexahedron.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/TensorProdBasisGradient_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/TensorProdBasisGradient_Hexahedron_test_2.F90)
!   with a different order in each direction
! - [test 3](|base|Hexahedron/examples/TensorProdBasisGradient_Hexahedron_test_3.F90)
!   with order 0 in some directions
!
! See also: [[TensorProdBasisGradient_Hexahedron1_]]

INTERFACE TensorProdBasisGradient_Hexahedron
  MODULE FUNCTION TensorProdBasisGradient_Hexahedron1( &
    p, q, r, xij, basisType1, basisType2, basisType3, alpha1, beta1, &
    lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p
    !! highest order in x1 direction
    INTEGER(I4B), INTENT(IN) :: q
    !! highest order in x2 direction
    INTEGER(I4B), INTENT(IN) :: r
    !! highest order in x3 direction
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    INTEGER(I4B), INTENT(IN) :: basisType1, basisType2, basisType3
    !! basis type in x1, x2 and x3 direction
    !! Monomial ! Jacobi ! Legendre ! Chebyshev ! Ultraspherical
    !! Heirarchical
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! `alpha1` is for `basisType1` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! `beta1` is for `basisType1` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! `lambda1` is for `basisType1` equal to "Ultraspherical"
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! `alpha2` is for `basisType2` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! `beta2` is for `basisType2` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! `lambda2` is for `basisType2` equal to "Ultraspherical"
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! `alpha3` is for `basisType3` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! `beta3` is for `basisType3` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! `lambda3` is for `basisType3` equal to "Ultraspherical"
    REAL(DFP) :: ans(SIZE(xij, 2), (p + 1) * (q + 1) * (r + 1), 3)
    !! gradients of the basis functions at the points `xij`
    !! The first index is the point of evaluation.
    !! The second index is the basis function number.
    !! The third index is the coordinate direction of the derivative.
  END FUNCTION TensorProdBasisGradient_Hexahedron1
END INTERFACE TensorProdBasisGradient_Hexahedron

INTERFACE OrthogonalBasisGradient_Hexahedron
  MODULE PROCEDURE TensorProdBasisGradient_Hexahedron1
END INTERFACE OrthogonalBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                        TensorProdBasisGradient_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-10-27
! summary: Evaluates the gradient of all tensor product basis functions on
!   the biunit hexahedron, into an existing array.
!
! Does the same as [[TensorProdBasisGradient_Hexahedron1]], but writes the
! values into `ans`. The caller must size `ans` to hold all values.
! The routine sets `dim1`, `dim2` and `dim3` to the part of `ans` that it
! fills.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/TensorProdBasis_Hexahedron__test_1.F90)
!
! See also: [[TensorProdBasisGradient_Hexahedron1]]

INTERFACE TensorProdBasisGradient_Hexahedron_
  MODULE SUBROUTINE TensorProdBasisGradient_Hexahedron1_( &
    p, q, r, xij, basisType1, basisType2, basisType3, ans, dim1, dim2, dim3, &
    alpha1, beta1, lambda1, alpha2, beta2, lambda2, alpha3, beta3, lambda3)
    INTEGER(I4B), INTENT(IN) :: p
    !! highest order in x1 direction
    INTEGER(I4B), INTENT(IN) :: q
    !! highest order in x2 direction
    INTEGER(I4B), INTENT(IN) :: r
    !! highest order in x3 direction
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    INTEGER(I4B), INTENT(IN) :: basisType1, basisType2, basisType3
    !! basis type in x1, x2 and x3 direction
    !! Monomials ! Jacobi ! Legendre ! Chebyshev ! Ultraspherical
    !! Heirarchical
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradients of the basis functions at the points `xij`
    !! The first index is the point of evaluation.
    !! The second index is the basis function number.
    !! The third index is the coordinate direction of the derivative.
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of entries written along each index of `ans`
    !! `dim1 = SIZE(xij, 2)`
    !! `dim2 = (p + 1) * (q + 1) * (r + 1)`
    !! `dim3 = 3`
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha1
    !! `alpha1` is for `basisType1` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta1
    !! `beta1` is for `basisType1` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda1
    !! `lambda1` is for `basisType1` equal to "Ultraspherical"
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha2
    !! `alpha2` is for `basisType2` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta2
    !! `beta2` is for `basisType2` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda2
    !! `lambda2` is for `basisType2` equal to "Ultraspherical"
    REAL(DFP), OPTIONAL, INTENT(IN) :: alpha3
    !! `alpha3` is for `basisType3` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: beta3
    !! `beta3` is for `basisType3` equal to "Jacobi"
    REAL(DFP), OPTIONAL, INTENT(IN) :: lambda3
    !! `lambda3` is for `basisType3` equal to "Ultraspherical"
  END SUBROUTINE TensorProdBasisGradient_Hexahedron1_
END INTERFACE TensorProdBasisGradient_Hexahedron_

INTERFACE OrthogonalBasisGradient_Hexahedron_
  MODULE PROCEDURE TensorProdBasisGradient_Hexahedron1_
END INTERFACE OrthogonalBasisGradient_Hexahedron_

!----------------------------------------------------------------------------
!                                      HeirarchicalBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns the gradient of the hierarchical basis on the biunit
!   hexahedron, with an order for each edge, facet and the cell.
!
! Evaluates the gradient of the hierarchical basis functions at the
! points `xij`. Each edge, each facet and the cell has its own order.
!
! The second dimension of `ans` holds these functions, in this order.
!
! 1. The 8 vertex functions.
! 2. The edge functions, edge by edge in the order of
!    [[EdgeConnectivity_Hexahedron]]. Each edge runs from its first to
!    its second vertex.
! 3. The facet functions, facet by facet in the order of
!    [[FacetConnectivity_Hexahedron]]. On a facet with vertices
!    (v1, v2, v3, v4) the functions are L_k1(s) L_k2(t), where s runs
!    from v1 to v2 and t from v1 to v4; k2 runs fastest.
! 4. The cell functions.
!
! With `edgeOrient` and `faceOrient` from the mesh, neighbouring elements
! give the same functions on a shared edge or facet.
!
! Index `i` of the first dimension belongs to the point `xij(:, i)`. The
! third dimension holds the derivatives along x, y and z.
!
! An order of 1 gives no function for that edge or facet. The pair
! `(pxy1, pxy2)` holds the orders along x and y on the two xy facets.
! The pairs `(pxz1, pxz2)` and `(pyz1, pyz2)` follow the same rule.
! `px1..px4` are the orders of the edges along x at (y, z) = (-1,-1),
! (1,-1), (-1,1), (1,1); `py1..py4` and `pz1..pz4` follow the same
! pattern.
!
! Changes:
!   - 2026-12-17: edges and facets follow the mesh order; optional
!     `edgeOrient` and `faceOrient` (#1177)
!
! The shape of `ans` is (number of points, n, 3). The formula gives n.
!
! Formula:
!   $$ n = 8 + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!   $$ + 2(p_{xy1}-1)(p_{xy2}-1) + 2(p_{xz1}-1)(p_{xz2}-1) $$
!   $$ + 2(p_{yz1}-1)(p_{yz2}-1) $$
!   $$ + \sum_{i=1}^{4} (p_{xi}-1) + \sum_{i=1}^{4} (p_{yi}-1)
!      + \sum_{i=1}^{4} (p_{zi}-1) $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasisGradient_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/HeirarchicalBasisGradient_Hexahedron_test_2.F90)
!   with edge and facet orientation
!
! See also: [[HeirarchicalBasisGradient_Hexahedron1_]],
! [[HeirarchicalBasisGradient_Hexahedron2]],
! [[HeirarchicalBasisGradient_Hexahedron3]]

INTERFACE HeirarchicalBasisGradient_Hexahedron
  MODULE FUNCTION HeirarchicalBasisGradient_Hexahedron1( &
    pb1, pb2, pb3, pxy1, pxy2, pxz1, pxz2, pyz1, pyz2, px1, px2, px3, px4, &
    py1, py2, py3, py4, pz1, pz2, pz3, pz4, xij, edgeOrient, faceOrient) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: pb1, pb2, pb3
    !! order of interpolation inside the cell in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: pxy1, pxy2
    !! orders along x and y on the two facets parallel to the xy plane
    INTEGER(I4B), INTENT(IN) :: pxz1, pxz2
    !! orders along x and z on the two facets parallel to the xz plane
    INTEGER(I4B), INTENT(IN) :: pyz1, pyz2
    !! orders along y and z on the two facets parallel to the yz plane
    INTEGER(I4B), INTENT(IN) :: px1, px2, px3, px4
    !! orders of the four edges parallel to the x axis
    INTEGER(I4B), INTENT(IN) :: py1, py2, py3, py4
    !! orders of the four edges parallel to the y axis
    INTEGER(I4B), INTENT(IN) :: pz1, pz2, pz3, pz4
    !! orders of the four edges parallel to the z axis
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP) :: ans(  &
      & SIZE(xij, 2), &
      &   8_I4B &
      & + (pb1 - 1_I4B) * (pb2 - 1_I4B) * (pb3 - 1_I4B) &
      & + (pxy1 - 1_I4B) * (pxy2 - 1_I4B) * 2_I4B  &
      & + (pxz1 - 1_I4B) * (pxz2 - 1_I4B) * 2_I4B  &
      & + (pyz1 - 1_I4B) * (pyz2 - 1_I4B) * 2_I4B  &
      & + (px1 + px2 + px3 + px4 - 4_I4B) &
      & + (py1 + py2 + py3 + py4 - 4_I4B) &
      & + (pz1 + pz2 + pz3 + pz4 - 4_I4B), &
      & 3_I4B)
    !! gradient values, index `i` of the first dimension belongs to the
    !! point `xij(:, i)`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Mode k of an
    !! edge is multiplied by `edgeOrient(e)**k`. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`
    !! in the order of [[FacetConnectivity_Hexahedron]], as set by
    !! [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
  END FUNCTION HeirarchicalBasisGradient_Hexahedron1
END INTERFACE HeirarchicalBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                    HeirarchicalBasisGradient_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Computes the gradient of the hierarchical basis on the biunit
!   hexahedron into an existing array, with an order for each edge, facet
!   and the cell.
!
! Does the same as [[HeirarchicalBasisGradient_Hexahedron1]], but writes
! the result into `ans`. The caller must size `ans` to hold at least
! `dim1` by `dim2` by `dim3` values.
!
! The routine sets `dim1`, `dim2` and `dim3` to the part of `ans` that it
! fills. Index `i` of the first dimension belongs to the point
! `xij(:, i)`. The second dimension holds the vertex, edge, facet and cell
! functions, in this order. The third dimension holds the derivatives
! along x, y and z.
!
! Formula:
!   $$ dim1 = \mathrm{SIZE}(xij, 2) $$
!   $$ dim2 = 8 + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!   $$ + 2(p_{xy1}-1)(p_{xy2}-1) + 2(p_{xz1}-1)(p_{xz2}-1) $$
!   $$ + 2(p_{yz1}-1)(p_{yz2}-1) $$
!   $$ + \sum_{i=1}^{4} (p_{xi}-1) + \sum_{i=1}^{4} (p_{yi}-1)
!      + \sum_{i=1}^{4} (p_{zi}-1) $$
!   $$ dim3 = 3 $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasisGradient_Hexahedron_test_1.F90)
!
! See also: [[HeirarchicalBasisGradient_Hexahedron1]]

INTERFACE HeirarchicalBasisGradient_Hexahedron_
  MODULE SUBROUTINE HeirarchicalBasisGradient_Hexahedron1_( &
    pb1, pb2, pb3, pxy1, pxy2, pxz1, pxz2, pyz1, pyz2, px1, px2, px3, px4, &
    py1, py2, py3, py4, pz1, pz2, pz3, pz4, xij, ans, dim1, dim2, dim3, &
    edgeOrient, faceOrient)
    INTEGER(I4B), INTENT(IN) :: pb1, pb2, pb3
    !! order of interpolation inside the cell in the x, y and z directions
    INTEGER(I4B), INTENT(IN) :: pxy1, pxy2
    !! orders along x and y on the two facets parallel to the xy plane
    INTEGER(I4B), INTENT(IN) :: pxz1, pxz2
    !! orders along x and z on the two facets parallel to the xz plane
    INTEGER(I4B), INTENT(IN) :: pyz1, pyz2
    !! orders along y and z on the two facets parallel to the yz plane
    INTEGER(I4B), INTENT(IN) :: px1, px2, px3, px4
    !! orders of the four edges parallel to the x axis
    INTEGER(I4B), INTENT(IN) :: py1, py2, py3, py4
    !! orders of the four edges parallel to the y axis
    INTEGER(I4B), INTENT(IN) :: pz1, pz2, pz3, pz4
    !! orders of the four edges parallel to the z axis
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradient values, at least (`dim1`, `dim2`, `dim3`)
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of entries written in each dimension of `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Mode k of an
    !! edge is multiplied by `edgeOrient(e)**k`. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`
    !! in the order of [[FacetConnectivity_Hexahedron]], as set by
    !! [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
  END SUBROUTINE HeirarchicalBasisGradient_Hexahedron1_
END INTERFACE HeirarchicalBasisGradient_Hexahedron_

!----------------------------------------------------------------------------
!                                     HeirarchicalBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Returns the gradient of the hierarchical basis on the biunit
!   hexahedron, with one order per direction.
!
! Evaluates the gradient of the hierarchical basis functions at the
! points `xij`. The orders are `p`, `q` and `r` along the x, y and z
! axes. All edges and facets use the order of the axes they span.
!
! The second dimension of `ans` holds these functions, in this order.
!
! 1. The 8 vertex functions.
! 2. The edge functions, edge by edge in the order of
!    [[EdgeConnectivity_Hexahedron]]. Each edge runs from its first to
!    its second vertex.
! 3. The facet functions, facet by facet in the order of
!    [[FacetConnectivity_Hexahedron]]. On a facet with vertices
!    (v1, v2, v3, v4) the functions are L_k1(s) L_k2(t), where s runs
!    from v1 to v2 and t from v1 to v4; k2 runs fastest.
! 4. The cell functions.
!
! With `edgeOrient` and `faceOrient` from the mesh, neighbouring elements
! give the same functions on a shared edge or facet.
!
! Index `i` of the first dimension belongs to the point `xij(:, i)`. The
! third dimension holds the derivatives along x, y and z.
!
! The shape of `ans` is (number of points, n, 3). The formula gives n.
!
! Formula:
!   $$ n = 8 + (p-1)(q-1)(r-1) + 2(p-1)(q-1) + 2(p-1)(r-1)
!      + 2(q-1)(r-1) + 4p + 4q + 4r - 12 $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasisGradient_Hexahedron_test_1.F90)
!
! See also: [[HeirarchicalBasisGradient_Hexahedron2_]],
! [[HeirarchicalBasisGradient_Hexahedron1]]

INTERFACE HeirarchicalBasisGradient_Hexahedron
  MODULE FUNCTION HeirarchicalBasisGradient_Hexahedron2( &
    p, q, r, xij) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! order of interpolation in the x, y and z directions
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP) :: ans( &
                 SIZE(xij, 2), 8_I4B &
                 + (p - 1_I4B) * (q - 1_I4B) * (r - 1_I4B) &
                 + (p - 1_I4B) * (q - 1_I4B) * 2_I4B &
                 + (p - 1_I4B) * (r - 1_I4B) * 2_I4B &
                 + (q - 1_I4B) * (r - 1_I4B) * 2_I4B &
                 + (4_I4B * p - 4_I4B) &
                 + (4_I4B * q - 4_I4B) &
                 + (4_I4B * r - 4_I4B), 3_I4B)
    !! gradient values, index `i` of the first dimension belongs to the
    !! point `xij(:, i)`
  END FUNCTION HeirarchicalBasisGradient_Hexahedron2
END INTERFACE HeirarchicalBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                    HeirarchicalBasisGradient_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-23
! summary: Computes the gradient of the hierarchical basis on the biunit
!   hexahedron into an existing array, with one order per direction.
!
! Does the same as [[HeirarchicalBasisGradient_Hexahedron2]], but writes
! the result into `ans`. The caller must size `ans` to hold at least
! `dim1` by `dim2` by `dim3` values.
!
! The routine sets `dim1`, `dim2` and `dim3` to the part of `ans` that it
! fills. Index `i` of the first dimension belongs to the point
! `xij(:, i)`. The second dimension holds the vertex, edge, facet and cell
! functions, in this order. The third dimension holds the derivatives
! along x, y and z.
!
! Formula:
!   $$ dim1 = \mathrm{SIZE}(xij, 2) $$
!   $$ dim2 = 8 + (p-1)(q-1)(r-1) + 2(p-1)(q-1) + 2(p-1)(r-1)
!      + 2(q-1)(r-1) + 4p + 4q + 4r - 12 $$
!   $$ dim3 = 3 $$
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HeirarchicalBasisGradient_Hexahedron_test_1.F90)
!
! See also: [[HeirarchicalBasisGradient_Hexahedron2]]

INTERFACE HeirarchicalBasisGradient_Hexahedron_
  MODULE SUBROUTINE HeirarchicalBasisGradient_Hexahedron2_( &
    p, q, r, xij, ans, dim1, dim2, dim3)
    INTEGER(I4B), INTENT(IN) :: p, q, r
    !! order of interpolation in the x, y and z directions
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradient values, at least (`dim1`, `dim2`, `dim3`)
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of entries written in each dimension of `ans`
  END SUBROUTINE HeirarchicalBasisGradient_Hexahedron2_
END INTERFACE HeirarchicalBasisGradient_Hexahedron_

!----------------------------------------------------------------------------
!                                       HeirarchicalBasisGradient_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Returns the gradient of the hierarchical basis on the biunit
!   hexahedron, with separate orders for each of the six facets.
!
! Does the same as [[HeirarchicalBasisGradient_Hexahedron1]], but takes the
! orders as arrays. Opposite facets can have different orders. Use it
! when neighbouring cells have different orders.
!
! The functions come in this order: vertices, edges, facets, cell. An
! edge of order 1 adds no function. A facet adds none if one of its two
! orders is 1.
!
! Index `i` of the first dimension belongs to the point `xij(:, i)`. The
! third dimension holds the derivatives along x, y and z.
!
! Formula:
!   $$ dim2 = 8 + \sum_{e=1}^{12} (p_e-1)
!      + \sum_{f=1}^{6} (p_{f1}-1)(p_{f2}-1) $$
!   $$ + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!
! Examples
!
! - [test 3](|base|Hexahedron/examples/HeirarchicalBasisGradient_Hexahedron_test_3.F90)
!
! See also: [[HeirarchicalBasisGradient_Hexahedron3_]],
! [[HeirarchicalBasisGradient_Hexahedron1]]

INTERFACE HeirarchicalBasisGradient_Hexahedron
  MODULE FUNCTION HeirarchicalBasisGradient_Hexahedron3( &
    cellOrder, faceOrder, edgeOrder, xij, edgeOrient, faceOrient) &
    RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: cellOrder(:)
    !! orders of the cell along x, y and z, size at least 3
    INTEGER(I4B), INTENT(IN) :: faceOrder(:, :)
    !! orders of the facets, at least 2 rows and 6 columns, in the order of
    !! [[FacetConnectivity_Hexahedron]]. For a facet (v1, v2, v3, v4),
    !! row 1 is the order from v1 to v2. Row 2 is the order from v1 to v4.
    !! The routine ignores any further rows.
    INTEGER(I4B), INTENT(IN) :: edgeOrder(:)
    !! orders of the edges, size at least 12, in the order of
    !! [[EdgeConnectivity_Hexahedron]]
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`,
    !! as set by [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
    REAL(DFP), ALLOCATABLE :: ans(:, :, :)
    !! gradient values, size (number of points, `dim2`, 3)
  END FUNCTION HeirarchicalBasisGradient_Hexahedron3
END INTERFACE HeirarchicalBasisGradient_Hexahedron

!----------------------------------------------------------------------------
!                                      HeirarchicalBasisGradient_Hexahedron_
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Computes the gradient of the hierarchical basis on the biunit
!   hexahedron into an existing array, with separate orders for each of
!   the six facets.
!
! Does the same as [[HeirarchicalBasisGradient_Hexahedron3]], but writes the
! result into `ans`. The caller must size `ans` to hold all functions.
!
! The routine sets `dim1`, `dim2` and `dim3` to the part of `ans` that it
! fills.
!
! Formula:
!   $$ dim2 = 8 + \sum_{e=1}^{12} (p_e-1)
!      + \sum_{f=1}^{6} (p_{f1}-1)(p_{f2}-1) $$
!   $$ + (p_{b1}-1)(p_{b2}-1)(p_{b3}-1) $$
!
! Examples
!
! - [test 3](|base|Hexahedron/examples/HeirarchicalBasisGradient_Hexahedron_test_3.F90)
!
! See also: [[HeirarchicalBasisGradient_Hexahedron3]]

INTERFACE HeirarchicalBasisGradient_Hexahedron_
  MODULE SUBROUTINE HeirarchicalBasisGradient_Hexahedron3_( &
    cellOrder, faceOrder, edgeOrder, xij, ans, dim1, dim2, dim3, &
    edgeOrient, faceOrient)
    INTEGER(I4B), INTENT(IN) :: cellOrder(:)
    !! orders of the cell along x, y and z, size at least 3
    INTEGER(I4B), INTENT(IN) :: faceOrder(:, :)
    !! orders of the facets, at least 2 rows and 6 columns, in the order of
    !! [[FacetConnectivity_Hexahedron]]. For a facet (v1, v2, v3, v4),
    !! row 1 is the order from v1 to v2. Row 2 is the order from v1 to v4.
    !! The routine ignores any further rows.
    INTEGER(I4B), INTENT(IN) :: edgeOrder(:)
    !! orders of the edges, size at least 12, in the order of
    !! [[EdgeConnectivity_Hexahedron]]
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! points of evaluation in xij format, size (3, number of points)
    REAL(DFP), INTENT(INOUT) :: ans(:, :, :)
    !! gradient values, at least (`dim1`, `dim2`, `dim3`)
    INTEGER(I4B), INTENT(OUT) :: dim1, dim2, dim3
    !! number of entries written in each dimension of `ans`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: edgeOrient(:)
    !! orientation of the twelve edges, 1 or -1, as stored by the mesh,
    !! in the order of [[EdgeConnectivity_Hexahedron]]. Default is 1.
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: faceOrient(:, :)
    !! orientation of the six facets, `faceOrient(1:3, j)` for facet `j`,
    !! as set by [[FaceShapeMetaData_Quadrangle]]. Default is `[1, 1, 1]`.
  END SUBROUTINE HeirarchicalBasisGradient_Hexahedron3_
END INTERFACE HeirarchicalBasisGradient_Hexahedron_

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE HexahedronInterpolationUtility
