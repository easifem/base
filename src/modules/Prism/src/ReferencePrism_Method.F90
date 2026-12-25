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
! date:         5 March 2021
! summary: This module contains methods for [[ReferencePrism_]]

MODULE ReferencePrism_Method
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePrism_
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE

PUBLIC :: PolyhedronVolume3D
PUBLIC :: Initiate
PUBLIC :: ReferencePrism
PUBLIC :: ReferencePrism_Pointer
PUBLIC :: HighOrderElement_Prism
PUBLIC :: Measure_Simplex_Prism
PUBLIC :: Quality_Prism
PUBLIC :: Contains_Point_Prism
PUBLIC :: GetEdgeConnectivity_Prism
PUBLIC :: GetFaceConnectivity_Prism
PUBLIC :: RefCoord_Prism
PUBLIC :: GetFaceElemType_Prism
PUBLIC :: FacetElements_Prism
PUBLIC :: ElementOrder_Prism
PUBLIC :: ElementType_Prism
PUBLIC :: TotalNodesInElement_Prism
PUBLIC :: TotalEntities_Prism
PUBLIC :: FacetTopology_Prism
PUBLIC :: ElementName_Prism

!----------------------------------------------------------------------------
!                                                               ElementName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-25
! summary: Returns the name of a prism element type as a string
!
! Returns `"Prism6"`, `"Prism15"` or `"Prism18"` for the matching
! element type.
! For any other value of `elemType`, it returns `"NONE"`.
!
! Examples
!
! - [test 1](|base|Prism/examples/ElementName_Prism_test_1.F90)
!
! See also: [[ElementType_Prism]]

INTERFACE
  MODULE PURE FUNCTION ElementName_Prism(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the element, or `"NONE"` if `elemType` is not a prism
  END FUNCTION ElementName_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                       FacetTopology_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-23
! summary:  Returns the topology of the facets of a prism
!
! This routine fills `ans(1:5)` with the topology of each facet.
! Facets 1 and 5 are triangles, and facets 2, 3 and 4 are quadrangles.
! The facets are in the order of [[GetFaceConnectivity_Prism]].
!
! Each facet lists its vertices first, then its edge nodes.
! The quadrangles of `Prism18` end with the centre node.
!
! For an unknown `elemType`, the facets have no nodes and the name 0.
!
! Changes:
!   - 2026-12-10: Implemented. It left `ans` unchanged before.
!
! Examples
!
! - [test 1](|base|Prism/examples/FacetTopology_Prism_test_1.F90)
!
! See also: [[FacetElements_Prism1]], [[FacetElements_Prism2]]

INTERFACE
  MODULE PURE SUBROUTINE FacetTopology_Prism(elemType, nptrs, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`
    INTEGER(I4B), INTENT(IN) :: nptrs(:)
    !! node numbers of the prism, one for each node
    TYPE(ReferenceTopology_), INTENT(INOUT) :: ans(:)
    !! topology of the facets, size at least 5
  END SUBROUTINE FacetTopology_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                 TotalEntities_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the number of nodes, edges, faces and cells of a prism
!
! The first entry is the number of nodes of `elemType`.
! The other entries are always 9 edges, 5 faces and 1 cell.
!
! Examples
!
! - [test 1](|base|Prism/examples/TotalEntities_Prism_test_1.F90)
!
! See also: [[TotalNodesInElement_Prism]]

INTERFACE
  MODULE PURE FUNCTION TotalEntities_Prism(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`
    INTEGER(I4B) :: ans(4)
    !! number of nodes, edges, faces and cells, in this order
  END FUNCTION TotalEntities_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                            TotalNodesInElement_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the number of nodes in a prism element
!
! The result is 6 for `Prism6`, 15 for `Prism15` and 18 for `Prism18`.
! For any other value of `elemType`, the result is 0.
!
! Examples
!
! - [test 1](|base|Prism/examples/TotalNodesInElement_Prism_test_1.F90)
!
! See also: [[TotalEntities_Prism]]

INTERFACE
  MODULE PURE FUNCTION TotalNodesInElement_Prism(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`
    INTEGER(I4B) :: ans
    !! number of nodes, or 0 if `elemType` is not a prism
  END FUNCTION TotalNodesInElement_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ElementType_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the prism element type from its name
!
! The name `"Prism"` or `"Prism6"` gives `Prism6`.
! The names `"Prism15"` and `"Prism18"` give `Prism15` and `Prism18`.
! Any other name gives 0.
! The comparison is case sensitive.
!
! Examples
!
! - [test 1](|base|Prism/examples/ElementType_Prism_test_1.F90)
!
! See also: [[ElementName_Prism]]

INTERFACE
  MODULE PURE FUNCTION ElementType_Prism(elemName) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: elemName
    !! element name
    INTEGER(I4B) :: ans
    !! element type, or 0 if the name is not known
  END FUNCTION ElementType_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ElementOrder_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the polynomial order of a prism element
!
! The order is 1 for `Prism6`, and 2 for `Prism15` and `Prism18`.
! For any other value of `elemType`, the order is 0.
!
! Examples
!
! - [test 1](|base|Prism/examples/ElementOrder_Prism_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION ElementOrder_Prism(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`
    INTEGER(I4B) :: ans
    !! order of the element, or 0 if `elemType` is not a prism
  END FUNCTION ElementOrder_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                   FacetElements_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-21
! summary:  Returns the facet elements of a reference prism
!
! This routine fills `ans(1:5)` with the reference element of each facet
! of `refelem`.
! Each facet copies `nsd` and the interpolation point type of `refelem`.
! Its element type and node numbers come from the topology of `refelem`.
!
! Changes:
!   - 2026-12-10: Implemented. It left `ans` unchanged before.
!
! Examples
!
! - [test 1](|base|Prism/examples/FacetElements_Prism_test_1.F90)
!
! See also: [[FacetElements_Prism2]], [[FacetTopology_Prism]]

INTERFACE FacetElements_Prism
  MODULE SUBROUTINE FacetElements_Prism1(refelem, ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference prism element
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! reference elements of the facets, size at least 5
  END SUBROUTINE FacetElements_Prism1
END INTERFACE FacetElements_Prism

!----------------------------------------------------------------------------
!                                                  FacetElements_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-21
! summary:  Returns the facet elements of a prism from its element type
!
! This routine fills `ans(1:5)` with the reference element of each facet
! of the prism `elemType`.
! The node numbers are the local node numbers of the prism.
! The points of each facet are equidistant.
!
! For an unknown `elemType`, the routine prints an error.
! It then leaves `ans` unchanged.
!
! Changes:
!   - 2026-12-10: Implemented. It left `ans` unchanged before.
!
! Examples
!
! - [test 1](|base|Prism/examples/FacetElements_Prism_test_1.F90)
!
! See also: [[FacetElements_Prism1]], [[FacetTopology_Prism]]

INTERFACE FacetElements_Prism
  MODULE SUBROUTINE FacetElements_Prism2(elemType, nsd, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! reference elements of the facets, size at least 5
  END SUBROUTINE FacetElements_Prism2
END INTERFACE FacetElements_Prism

!----------------------------------------------------------------------------
!                                                       Initiate@Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:         2021-03-01
! summary: Initiates a first-order reference prism, `Prism6`
!
! This routine first deallocates `obj`.
! It then sets `obj` to a linear prism with 6 nodes, 9 edges and 5 faces.
!
! The routine picks the node coordinates and the domain name as follows.
!
! 1. If `xij` is present, `obj%xij` is `xij(1:3, 1:6)`.
!    The domain name is `"UNIT"` or `"BIUNIT"` when the coordinates match
!    that reference prism.
!    Otherwise, it is `"GENERAL"`.
! 2. Otherwise, if `domainName` is present, the routine stores it in
!    upper case.
!    For `"UNIT"` and `"BIUNIT"`, the coordinates are those of that
!    reference prism.
!    For any other name, `obj%xij` is not set.
! 3. If neither is present, the domain is `"UNIT"`.
!
! @note
! The routine skips `domainName` when `xij` is present.
! @endnote
!
! Examples
!
! - [test 1](|base|Prism/examples/ReferencePrism_test_1.F90)
! - [test 2](|base|Prism/examples/ReferencePrism_test_2.F90)
!   face topology
!
! See also: [[Reference_Prism]]

INTERFACE Initiate
  MODULE SUBROUTINE Initiate_Ref_Prism(obj, nsd, xij, domainName)
    CLASS(ReferencePrism_), INTENT(INOUT) :: obj
    !! reference prism to initiate
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! node coordinates, at least 3 rows and 6 columns; only the
    !! first 3 rows and 6 columns are used
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"`, `"BIUNIT"` or `"GENERAL"`; default `"UNIT"`
  END SUBROUTINE Initiate_Ref_Prism
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                            ReferencePrism@Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns a first-order reference prism, `Prism6`
!
! This function builds a [[ReferencePrism_]] with the same rules as
! [[Initiate_Ref_Prism]].
!
! Examples
!
! - [test 1](|base|Prism/examples/ReferencePrism_test_1.F90)
!
! See also: [[Initiate_Ref_Prism]], [[Reference_Prism_Pointer]]

INTERFACE ReferencePrism
  MODULE FUNCTION Reference_Prism(nsd, xij, domainName) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! node coordinates, at least 3 rows and 6 columns
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"`, `"BIUNIT"` or `"GENERAL"`; default `"UNIT"`
    TYPE(ReferencePrism_) :: obj
    !! the reference prism
  END FUNCTION Reference_Prism
END INTERFACE ReferencePrism

!----------------------------------------------------------------------------
!                                   ReferencePrism_Pointer@Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns a pointer to a first-order reference prism, `Prism6`
!
! This function allocates a [[ReferencePrism_]] and initiates it with
! the same rules as [[Initiate_Ref_Prism]].
!
! @note
! The caller owns the pointer and must deallocate it.
! @endnote
!
! Examples
!
! - [test 1](|base|Prism/examples/ReferencePrism_test_1.F90)
!
! See also: [[Reference_Prism]]

INTERFACE ReferencePrism_Pointer
  MODULE FUNCTION Reference_Prism_Pointer(nsd, xij, domainName) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! node coordinates, at least 3 rows and 6 columns
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"`, `"BIUNIT"` or `"GENERAL"`; default `"UNIT"`
    CLASS(ReferencePrism_), POINTER :: obj
    !! pointer to the new reference prism
  END FUNCTION Reference_Prism_Pointer
END INTERFACE ReferencePrism_Pointer

!----------------------------------------------------------------------------
!                                               LagrangeElement@Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Builds a high-order prism from a first-order prism
!
! Builds a prism of order `order` in `obj`. The vertices and the domain
! name come from `refelem`. `Initiate_Ref_Prism` stores this routine as
! the `highOrderElement` of a [[ReferencePrism_]].
!
! The result is `Prism6` for order 1 and `Prism18` for order 2. The nodes
! come from [[InterpolationPoint_Prism]]. The connectivity comes from
! [[GetEdgeConnectivity_Prism]] and [[GetFaceConnectivity_Prism]].
!
! The routine deletes the old content of `obj` first.
!
! @note
! Only orders 1 and 2 are supported, because there is no element
! type for a higher order. For another order, or if `ipType` has no prism
! points, the routine prints an error. Then `obj` is empty and
! `obj%name` is 0.
! @endnote
!
! Changes:
!   - 2026-12-21: Implemented. It did nothing before. It is not `PURE`
!     any more.
!
! Examples
!
! - [test 1](|base|Prism/examples/HighOrderElement_Prism_test_1.F90)
!
! See also: [[InterpolationPoint_Prism]], [[FacetElements_Prism]]

INTERFACE
  MODULE SUBROUTINE HighOrderElement_Prism(refelem, order, obj, ipType)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! first-order reference prism
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the high-order prism, 1 or 2
    CLASS(ReferenceElement_), INTENT(INOUT) :: obj
    !! the high-order prism
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
  END SUBROUTINE HighOrderElement_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                  MeasureSimplex@Geometry
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns the volume of a first-order prism
!
! This function computes the volume of the prism with node coordinates
! `XiJ`.
! It reads the face layout from `RefElem`.
! It uses only the first 3 rows and 6 columns of `XiJ`.
!
! Examples
!
! - [test 1](|base|Prism/examples/Measure_Simplex_Prism_test_1.F90)
!
! See also: [[PolyhedronVolume3D]]

INTERFACE
  MODULE PURE FUNCTION Measure_Simplex_Prism(RefElem, XiJ) RESULT(Ans)
    CLASS(ReferenceElement_), INTENT(IN) :: RefElem
    !! reference element of the prism
    REAL(DFP), INTENT(IN) :: XiJ(:, :)
    !! node coordinates, at least 3 rows and 6 columns
    REAL(DFP) :: Ans
    !! volume of the prism
  END FUNCTION Measure_Simplex_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                             Quality_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns a quality measure of a prism
!
! Returns the quality measure of a prism that `measure` selects.
! Use a member of `QualityMeasure` for `measure`.
! Only the first six columns of `xij` are used.
! The supported measures are:
!
! 1. `QualityMeasure%area`: the volume, as [[Measure_Simplex_Prism]] gives
!    it. It is negative for an inverted prism.
! 2. `QualityMeasure%maxAngle`: the largest dihedral angle.
! 3. `QualityMeasure%minAngle`: the smallest dihedral angle.
! 4. `QualityMeasure%AngleRatio`: the smallest ratio of a dihedral angle to
!    the same angle of a regular prism. This angle is $\pi/3$ between two
!    quadrangles, and $\pi/2$ between a triangle and a quadrangle.
! 5. `QualityMeasure%EdgeRatio`: the shortest edge, divided by the longest
!    edge.
! 6. `QualityMeasure%AspectRatio` (also `Default`): the longest edge times
!    the surface area, divided by $2 + 4\sqrt{3}$ times the volume. It is
!    `HUGE` for a prism of zero volume.
! 7. `QualityMeasure%ScaledJacobian`: the smallest scaled Jacobian of the
!    six vertices. It is negative if the prism is inverted at a vertex.
!
! A regular prism has equilateral triangles and square faces. Its ratios
! and its scaled Jacobian are 1.
!
! A dihedral angle is the angle between two faces at their common edge.
! The quadrangles can be warped. So the function computes the angles at
! each vertex, from the three edges that meet there. Angles are in
! radians.
!
! @note
! The angles and the ratios do not detect an inverted prism.
! @endnote
!
! @note
! `QualityMeasure%RadiusRatio` gives 0, because most prisms have no
! sphere through all vertices. Any other value of `measure` also gives 0.
! @endnote
!
! Changes:
!   - 2026-12-21: Implemented. It returned 0 before.
!
! Returns:
!   ans : REAL(DFP) - the selected quality measure
!
! Formula:
!   $$ \text{AspectRatio} = \frac{h_{\max} S}{(2 + 4 \sqrt{3}) |V|} $$
!   $$ \text{ScaledJacobian} = \frac{2}{\sqrt{3}} \min_k
!      \frac{(a_k \times b_k) \cdot c_k}{|a_k| |b_k| |c_k|} $$
!
! Here $a_k$, $b_k$ and $c_k$ are the three edges at vertex $k$.
!
! Examples
!
! - [test 1](|base|Prism/examples/Quality_Prism_test_1.F90)
!
! See also: [[Measure_Simplex_Prism]], [[Quality_Tetrahedron]]

INTERFACE
  MODULE FUNCTION Quality_Prism(refelem, xij, measure) RESULT(Ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element of the prism; the volume and the aspect ratio use
    !! its faces
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! node coordinates, one node per column, at least 3 by 6
    INTEGER(I4B), INTENT(IN) :: measure
    !! quality measure, a member of `QualityMeasure`
    REAL(DFP) :: Ans
    !! quality of the prism
  END FUNCTION Quality_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                     POLYHEDRONVOLUME3D
!----------------------------------------------------------------------------

!> author: John Burkardt, Vikas Sharma
! date:  2023-08-08
! summary: Computes the volume of a polyhedron in 3D
!
! This routine returns the volume of a polyhedron given by its faces.
! It splits each face into triangles and adds the signed volume of
! each triangle.
! The vertices of each face must be in neighbouring order.
! The face orientation must be the same for all faces.
! Otherwise the sign of the result can be wrong.
!
! The code is adapted from John Burkardt and is distributed under the
! GNU LGPL license.
!
! Examples
!
! - [test 1](|base|Prism/examples/PolyhedronVolume3D_test_1.F90)
!
! See also: [[Measure_Simplex_Prism]]

INTERFACE
  MODULE PURE SUBROUTINE PolyhedronVolume3D(  &
     & coord, order_max, face_num, node, &
     & node_num, order, ans)
    INTEGER(I4B), INTENT(IN) :: order_max
    !! maximum number of vertices in a face
    INTEGER(I4B), INTENT(IN) :: face_num
    !! number of faces of the polyhedron
    INTEGER(I4B), INTENT(IN) :: node(face_num, order_max)
    !! face `i` has the vertices `node(i, 1)` to `node(i, order(i))`
    INTEGER(I4B), INTENT(IN) :: node_num
    !! number of points stored in `coord`
    REAL(DFP), INTENT(IN) :: coord(3, node_num)
    !! coordinates of the vertices, one column per vertex
    INTEGER(I4B), INTENT(IN) :: order(face_num)
    !! number of vertices in each face
    REAL(DFP), INTENT(OUT) :: ans
    !! volume of the polyhedron
  END SUBROUTINE PolyhedronVolume3D
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Contains_Point_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Checks whether a point lies in a prism
!
! Returns true if the point `x` lies in the prism. The vertices are the
! first six columns of `xij`. The routine ignores the other columns, so
! the edges are straight also for a high-order element. The three
! quadrangular faces can be warped. The prism can have either orientation.
!
! The prism is a hexahedron in which vertices 3 and 4 are the same point,
! and vertices 7 and 8 too. The routine passes the vertices
! `[1, 2, 3, 3, 4, 5, 6, 6]` to [[Contains_Point_Hexahedron]].
! That routine describes the method, the tolerance and the limits. A point
! on a face is in the prism. If the volume is zero, the result is false.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `x` lies in the prism
!
! Examples
!
! - [test 1](|base|Prism/examples/Contains_Point_Prism_test_1.F90)
!
! See also: [[Contains_Point_Hexahedron]], [[RefCoord_Prism]]

INTERFACE
  MODULE PURE FUNCTION Contains_Point_Prism(refelem, xij, x) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference prism; its data is not used
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, at least 3 by 6
    REAL(DFP), INTENT(IN) :: x(:)
    !! point to test, at least 3 entries
    LOGICAL(LGT) :: ans
    !! true if `x` lies in the prism
  END FUNCTION Contains_Point_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetEdgeConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-08
! summary:  Returns the node connectivity of the 9 edges of a prism
!
! This routine writes the local node numbers of each edge into `con`.
! Column `j` of `con` holds edge `j`.
! Each column lists the two vertices first.
! The `order - 1` inner nodes of the edge follow.
! The inner nodes run from the lower vertex to the higher vertex.
!
! @note
! The routine writes at most `SIZE(con, 1)` rows.
! It drops the nodes that do not fit.
! @endnote
!
! @note
! The routine ignores `opt`.
! The node numbers are the same for both approximations.
! @endnote
!
! Changes:
!   - 2026-12-10: Uses `order`. It always wrote the vertices only before.
!
! Examples
!
! - [test 1](|base|Prism/examples/GetEdgeConnectivity_Prism_test_1.F90)
! - [test 2](|base|Prism/examples/GetEdgeConnectivity_Prism_test_2.F90)
!   with high orders
!
! See also: [[GetFaceConnectivity_Prism]]

INTERFACE
  MODULE PURE SUBROUTINE GetEdgeConnectivity_Prism(con, opt, order, &
                                                   nrow, ncol)
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! edge connectivity, `order + 1` rows and 9 columns
    !! the user must allocate it, with at least 2 rows
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! 1 for hierarchical, 2 for Lagrange approximation; not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! element order; default 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow
    !! number of rows written in `con`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncol
    !! number of columns written in `con`, always 9
  END SUBROUTINE GetEdgeConnectivity_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetFaceConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-08
! summary:  Returns the node connectivity of the 5 faces of a prism
!
! This routine writes the local node numbers of each face into `con`.
! Column `j` of `con` holds face `j`.
! Faces 1 and 5 are triangles, and faces 2, 3 and 4 are quadrangles.
!
! Each column lists the nodes in this order:
!
! 1. the vertices,
! 2. the nodes on the edges of the face,
! 3. the nodes inside the face.
!
! This is the order of the points of a triangle or a quadrangle with the
! same vertices. The node numbers are those of
! [[EquidistancePoint_Prism]].
!
! The number of rows is `(order + 1)**2`, the number of nodes of a
! quadrangle.
! The columns of the triangles are shorter.
! The routine fills their remaining entries with 0.
!
! @note
! The routine writes at most `SIZE(con, 1)` rows.
! It drops the nodes that do not fit.
! With 8 rows and order 2, the result is the connectivity of `Prism15`.
! @endnote
!
! Changes:
!   - 2026-12-10: Uses `order`. It always wrote the vertices only before.
!   - 2026-12-21: Includes the nodes inside the faces for order 3 and higher.
!   - 2026-12-25: Removed the argument `opt`, which had no effect.
!
! Examples
!
! - [test 1](|base|Prism/examples/GetFaceConnectivity_Prism_test_1.F90)
! - [test 2](|base|Prism/examples/GetFaceConnectivity_Prism_test_2.F90)
!   with high orders
! - [test 3](|base|Prism/examples/GetFaceConnectivity_Prism_test_3.F90)
!   compares the nodes with points of a triangle and a quadrangle
!
! See also: [[GetEdgeConnectivity_Prism]]

INTERFACE
  MODULE PURE SUBROUTINE GetFaceConnectivity_Prism(con, order, nrow, ncol)
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! face connectivity, at least 4 rows and 5 columns
    !! the user must allocate it
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! element order; default 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow
    !! number of rows written in `con`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncol
    !! number of columns written in `con`, always 5
  END SUBROUTINE GetFaceConnectivity_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                                            RefCoord_Prism
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-08-09
! summary:  Returns the node coordinates of a reference prism
!
! Returns the 3 by 6 coordinates of the reference prism named
! `refPrism`, one column per vertex.
!
! - `"UNIT"`: the triangle (0,0), (1,0), (0,1) times $[0, 1]$.
! - `"BIUNIT"`: the triangle (-1,-1), (1,-1), (-1,1) times $[-1, 1]$.
!
! Vertices 1, 2 and 3 form the bottom face. Vertices 4, 5 and 6 lie
! above them. Only the first letter of `refPrism` is read: `B` or `b`
! gives the biunit prism, any other name the unit prism.
!
! Changes:
!   - 2026-12-14: Implemented. It always returned zeros before.
!
! Examples
!
! - [test 1](|base|Prism/examples/RefCoord_Prism_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION RefCoord_Prism(refPrism) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: refPrism
    !! name of the reference prism, for example `"UNIT"`
    REAL(DFP) :: ans(3, 6)
    !! node coordinates, one column per node
  END FUNCTION RefCoord_Prism
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element types and node counts of all prism faces
!
! This routine fills `faceElemType` with the type of each of the 5 faces.
! It fills `tFaceNodes` with the number of nodes in each face.
! Each output is filled only when it is present.
! Faces 1 and 5 are triangles, and faces 2, 3 and 4 are quadrangles.
!
! - `Prism6` has the faces `Triangle3` and `Quadrangle4`.
! - `Prism15` has the faces `Triangle6` and `Quadrangle8`.
! - `Prism18` has the faces `Triangle6` and `Quadrangle9`.
!
! If `elemType` is absent, the routine uses `Prism6`.
! For any other `elemType`, the outputs are 0.
!
! @note
! The routine ignores `opt`.
! @endnote
!
! Changes:
!   - 2026-12-10: Uses `elemType`. It always returned the faces of
!     `Prism6` before.
!
! Examples
!
! - [test 1](|base|Prism/examples/GetFaceElemType_Prism_test_1.F90)
! - [test 2](|base|Prism/examples/GetFaceElemType_Prism_test_2.F90)
!   with quadratic prisms
! - [test 3](|base|Prism/examples/GetFaceElemType_Prism_test_3.F90)
!   with every face and with unknown types
!
! See also: [[GetFaceElemType_Prism2]]

INTERFACE GetFaceElemType_Prism
  MODULE PURE SUBROUTINE GetFaceElemType_Prism1(elemType, faceElemType, &
                                                tFaceNodes, opt)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`; default `Prism6`
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: faceElemType(:)
    !! element type of each face, size at least 5
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: tFaceNodes(:)
    !! total number of nodes in each face, size at least 5
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! 1 for hierarchical, 2 for Lagrange approximation; not used
  END SUBROUTINE GetFaceElemType_Prism1
END INTERFACE GetFaceElemType_Prism

!----------------------------------------------------------------------------
!                                        GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element type and node count of one prism face
!
! This routine returns the type of the face `localFaceNumber`.
! It also returns the number of nodes in that face.
! Faces 1 and 5 are triangles, and faces 2, 3 and 4 are quadrangles.
! [[GetFaceElemType_Prism1]] lists the face types of each prism.
!
! For an unknown `elemType` or face number, the outputs are 0.
!
! @note
! The routine ignores `opt`.
! @endnote
!
! Changes:
!   - 2026-12-10: Uses `elemType`. It always returned the faces of
!     `Prism6` before.
!
! Examples
!
! - [test 1](|base|Prism/examples/GetFaceElemType_Prism_test_1.F90)
! - [test 2](|base|Prism/examples/GetFaceElemType_Prism_test_2.F90)
!   with quadratic prisms
! - [test 3](|base|Prism/examples/GetFaceElemType_Prism_test_3.F90)
!   with every face and with unknown types
!
! See also: [[GetFaceElemType_Prism1]]

INTERFACE GetFaceElemType_Prism
  MODULE PURE SUBROUTINE GetFaceElemType_Prism2( &
    elemType, localFaceNumber, faceElemType, tFaceNodes, opt)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type: `Prism6`, `Prism15` or `Prism18`
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number, from 1 to 5
    INTEGER(I4B), INTENT(OUT) :: faceElemType
    !! element type of the face
    INTEGER(I4B), INTENT(OUT) :: tFaceNodes
    !! total number of nodes in the face
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! 1 for hierarchical, 2 for Lagrange approximation; not used
  END SUBROUTINE GetFaceElemType_Prism2
END INTERFACE GetFaceElemType_Prism

END MODULE ReferencePrism_Method
