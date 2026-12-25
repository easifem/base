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
! summary: This module contains methods for [[ReferencePyramid_]]

MODULE ReferencePyramid_Method
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferencePyramid_
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: Initiate
PUBLIC :: ReferencePyramid
PUBLIC :: ReferencePyramid_Pointer
PUBLIC :: HighOrderElement_Pyramid
PUBLIC :: Measure_Simplex_Pyramid
PUBLIC :: Quality_Pyramid
PUBLIC :: Contains_Point_Pyramid
PUBLIC :: GetEdgeConnectivity_Pyramid
PUBLIC :: GetFaceConnectivity_Pyramid
PUBLIC :: RefCoord_Pyramid
PUBLIC :: GetFaceElemType_Pyramid
PUBLIC :: FacetElements_Pyramid
PUBLIC :: ElementOrder_Pyramid
PUBLIC :: ElementType_Pyramid
PUBLIC :: TotalNodesInElement_Pyramid
PUBLIC :: TotalEntities_Pyramid
PUBLIC :: FacetTopology_Pyramid
PUBLIC :: ElementName_Pyramid

!----------------------------------------------------------------------------
!                                                               ElementName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-25
! summary: Returns the name of a pyramid element from its element type
!
! Returns `"Pyramid5"`, `"Pyramid13"` or `"Pyramid14"` for the types
! `Pyramid5`, `Pyramid13` and `Pyramid14`.
! For any other value it returns `"NONE"`.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/ElementName_Pyramid_test_1.F90)
!
! See also: [[ElementType_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION ElementName_Pyramid(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Pyramid5`
    CHARACTER(:), ALLOCATABLE :: ans
    !! element name, or `"NONE"` if `elemType` is not a pyramid
  END FUNCTION ElementName_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                             FacetTopology_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-23
! summary:  Returns the topology of the facets of a pyramid element
!
! Fills the node numbers, the element type and the dimension of all 5 faces.
! Face 1 is the quadrangle base and faces 2 to 5 are triangles.
! [[GetFaceElemType_Pyramid1]] lists the face types of each pyramid.
!
! The corner nodes of a face come first, then its edge nodes.
! The base of `Pyramid14` also has a centre node, which comes last.
!
! For an unknown `elemType`, each face has the name 0 and no nodes.
!
! Changes:
!   - 2026-12-10: Implemented. It did not change `ans` before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/FacetTopology_Pyramid_test_1.F90)
!
! See also: [[GetFaceConnectivity_Pyramid]]

INTERFACE
  MODULE PURE SUBROUTINE FacetTopology_Pyramid(elemType, nptrs, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! `Pyramid5`, `Pyramid13` or `Pyramid14`
    INTEGER(I4B), INTENT(IN) :: nptrs(:)
    !! node numbers of the element, one for each of its nodes
    TYPE(ReferenceTopology_), INTENT(INOUT) :: ans(:)
    !! topology of each face, size at least 5
  END SUBROUTINE FacetTopology_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                 TotalEntities_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the number of entities in a pyramid element
!
! Returns the number of nodes, edges, faces and volumes.
! A pyramid has 8 edges, 5 faces and 1 volume.
! The number of nodes depends on `elemType`.
! For an unknown `elemType` the number of nodes is 0.
!
! Changes:
!   - 2026-12-10: Returns 8 edges instead of 9
!
! Returns:
!   ans : INTEGER(I4B)(4) - nodes, edges, faces, volumes
!
! Examples
!
! - [test 1](|base|Pyramid/examples/TotalEntities_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/TotalEntities_Pyramid_test_2.F90)
!
! See also: [[TotalNodesInElement_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION TotalEntities_Pyramid(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Pyramid5`
    INTEGER(I4B) :: ans(4)
    !! entity counts in the order nodes, edges, faces, volumes
  END FUNCTION TotalEntities_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                            TotalNodesInElement_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the number of nodes in a pyramid element
!
! Returns 5, 13 or 14 for `Pyramid5`, `Pyramid13` or `Pyramid14`.
! For any other value it returns 0.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/TotalEntities_Pyramid_test_1.F90)
!
! See also: [[TotalEntities_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION TotalNodesInElement_Pyramid(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Pyramid5`
    INTEGER(I4B) :: ans
    !! number of nodes, or 0 if `elemType` is not a pyramid
  END FUNCTION TotalNodesInElement_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ElementType_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the element type of a pyramid from its name
!
! The name is case sensitive.
! `"Pyramid"` and `"Pyramid5"` give `Pyramid5`.
! `"Pyramid13"` gives `Pyramid13` and `"Pyramid14"` gives `Pyramid14`.
! Any other name gives 0.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/ElementName_Pyramid_test_1.F90)
!
! See also: [[ElementName_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION ElementType_Pyramid(elemName) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: elemName
    !! element name, for example `"Pyramid13"`
    INTEGER(I4B) :: ans
    !! element type, or 0 if `elemName` is not a pyramid name
  END FUNCTION ElementType_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ElementOrder_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the polynomial order of a pyramid element
!
! Returns 1 for `Pyramid5` and 2 for `Pyramid13` and `Pyramid14`.
! For any other value it returns 0.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/TotalEntities_Pyramid_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION ElementOrder_Pyramid(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Pyramid5`
    INTEGER(I4B) :: ans
    !! element order, or 0 if `elemType` is not a pyramid
  END FUNCTION ElementOrder_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                   FacetElements_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-21
! summary:  Returns the facet elements of a pyramid reference element
!
! @warning
! This routine is not implemented yet.
! It prints an error to `stderr` and does not change `ans`.
! @endwarning
!
! Changes:
!   - 2026-12-10: Prints an error instead of doing nothing
!
! Examples
!
! - [test 1](|base|Pyramid/examples/FacetElements_Pyramid_test_1.F90)
!
! See also: [[FacetElements_Pyramid2]]

INTERFACE FacetElements_Pyramid
  MODULE SUBROUTINE FacetElements_Pyramid1(refelem, ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element of the pyramid
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! reference elements of the facets
  END SUBROUTINE FacetElements_Pyramid1
END INTERFACE FacetElements_Pyramid

!----------------------------------------------------------------------------
!                                                  FacetElements_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-21
! summary:  Returns the facet elements of a pyramid from its element type
!
! @warning
! This routine is not implemented yet.
! It prints an error to `stderr` and does not change `ans`.
! @endwarning
!
! Changes:
!   - 2026-12-10: Prints an error instead of doing nothing
!
! Examples
!
! - [test 1](|base|Pyramid/examples/FacetElements_Pyramid_test_1.F90)
!
! See also: [[FacetElements_Pyramid1]]

INTERFACE FacetElements_Pyramid
  MODULE SUBROUTINE FacetElements_Pyramid2(elemType, nsd, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Pyramid5`
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! reference elements of the facets
  END SUBROUTINE FacetElements_Pyramid2
END INTERFACE FacetElements_Pyramid

!----------------------------------------------------------------------------
!                                                          Initiate@Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Initiates a [[ReferencePyramid_]] object
!
! Sets up a linear pyramid with 5 nodes, 8 edges and 5 faces.
! Face 1 is the quadrangle base and faces 2 to 5 are triangles.
! The face nodes come from [[FacetConnectivity_Pyramid]].
! It first deletes any earlier content of `obj`.
!
! The node coordinates follow these rules.
!
! 1. If `xij` is present, it gives the coordinates.
!    The domain name becomes `"UNIT"` or `"BIUNIT"` when `xij` matches
!    that reference pyramid.
!    Otherwise it becomes `"GENERAL"`.
! 2. Otherwise, if `domainName` is present, it sets the domain name.
!    Only `"UNIT"` and `"BIUNIT"` also give coordinates.
! 3. Otherwise the domain name is `"UNIT"`.
!
! Changes:
!   - 2026-12-10: Corrected the names and nodes of the faces
!
! Examples
!
! - [test 1](|base|Pyramid/examples/ReferencePyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/ReferencePyramid_test_2.F90)
!
! See also: [[Reference_Pyramid]]

INTERFACE Initiate
  MODULE SUBROUTINE Initiate_Ref_Pyramid(obj, nsd, xij, domainName)
    CLASS(ReferencePyramid_), INTENT(INOUT) :: obj
    !! reference pyramid to initiate
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! node coordinates, at least 3 rows and 5 columns; the routine
    !! reads only the first 3 rows and 5 columns
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"`, `"BIUNIT"` or another name; ignored if `xij` is present
  END SUBROUTINE Initiate_Ref_Pyramid
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                                  ReferencePyramid@Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns a [[ReferencePyramid_]] object
!
! Creates a reference pyramid.
! The arguments have the same meaning as in [[Initiate_Ref_Pyramid]].
!
! Examples
!
! - [test 1](|base|Pyramid/examples/ReferencePyramid_test_1.F90)
!
! See also: [[Initiate_Ref_Pyramid]]

INTERFACE ReferencePyramid
  MODULE FUNCTION Reference_Pyramid(nsd, xij, domainName) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! node coordinates, at least 3 rows and 5 columns
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"`, `"BIUNIT"` or another name; ignored if `xij` is present
    TYPE(ReferencePyramid_) :: obj
    !! the new reference pyramid
  END FUNCTION Reference_Pyramid
END INTERFACE ReferencePyramid

!----------------------------------------------------------------------------
!                                          ReferencePyramid_Pointer@Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns a pointer to a new [[ReferencePyramid_]] object
!
! Allocates a reference pyramid and initiates it.
! The arguments have the same meaning as in [[Initiate_Ref_Pyramid]].
! The caller must deallocate the pointer.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/ReferencePyramid_test_1.F90)
!
! See also: [[Initiate_Ref_Pyramid]]

INTERFACE ReferencePyramid_Pointer
  MODULE FUNCTION Reference_Pyramid_Pointer(nsd, xij, domainName) &
    & RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! node coordinates, at least 3 rows and 5 columns
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"`, `"BIUNIT"` or another name; ignored if `xij` is present
    CLASS(ReferencePyramid_), POINTER :: obj
    !! pointer to the new reference pyramid
  END FUNCTION Reference_Pyramid_Pointer
END INTERFACE ReferencePyramid_Pointer

!----------------------------------------------------------------------------
!                                                    LagrangeElement@Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Builds a high order pyramid from a reference element
!
! Builds a pyramid of order `Order` in `obj`. The vertices and the domain
! name come from `RefElem`. `Initiate_Ref_Pyramid` stores this routine as
! the `highOrderElement` of a [[ReferencePyramid_]].
!
! The result is `Pyramid5` for order 1 and `Pyramid14` for order 2. The
! nodes come from [[InterpolationPoint_Pyramid]]. The connectivity comes
! from [[GetEdgeConnectivity_Pyramid]] and [[GetFaceConnectivity_Pyramid]].
!
! The routine deletes the old content of `obj` first.
!
! @note
! Only orders 1 and 2 are supported, because there is no element type for a
! higher order. For another order, or if `ipType` has no pyramid points, the
! routine prints an error. Then `obj` is empty and `obj%name` is 0.
! @endnote
!
! Changes:
!   - 2026-12-10: Prints an error instead of doing nothing.
!     It is no longer pure.
!   - 2026-12-23: Implemented.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/HighOrderElement_Pyramid_test_1.F90)
!
! See also: [[InterpolationPoint_Pyramid]]

INTERFACE
  MODULE SUBROUTINE HighOrderElement_Pyramid(RefElem, Order, obj, ipType)
    CLASS(ReferenceElement_), INTENT(IN) :: RefElem
    !! first-order reference pyramid
    INTEGER(I4B), INTENT(IN) :: Order
    !! order of the high order pyramid, 1 or 2
    CLASS(ReferenceElement_), INTENT(INOUT) :: obj
    !! high order element
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
  END SUBROUTINE HighOrderElement_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                   MeasureSimplex@Geometry
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns the volume of a pyramid
!
! Returns the volume of the pyramid with the node coordinates `XiJ`.
! The faces come from the facet matrix of `RefElem`.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/Measure_Simplex_Pyramid_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION Measure_Simplex_Pyramid(RefElem, XiJ) RESULT(Ans)
    CLASS(ReferenceElement_), INTENT(IN) :: RefElem
    !! reference pyramid
    REAL(DFP), INTENT(IN) :: XiJ(:, :)
    !! node coordinates, one node per column.
    !! The size is at least 3 by 5.
    !! Only the first 3 rows and 5 columns count.
    REAL(DFP) :: Ans
    !! volume of the pyramid
  END FUNCTION Measure_Simplex_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                      Contains_Point_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Checks whether a point lies in a pyramid
!
! Returns true if the point `x` lies in the pyramid. The vertices are the
! first five columns of `xij`. The routine ignores the other columns, so
! the edges are straight also for a high-order element. The base can be
! warped. The pyramid can have either orientation.
!
! The pyramid is a hexahedron in which the four top vertices are the same
! point, the apex. The routine passes the vertices
! `[1, 2, 3, 4, 5, 5, 5, 5]` to [[Contains_Point_Hexahedron]].
! That routine describes the method, the tolerance and the limits. A point
! on a face is in the pyramid. If the volume is zero, the result is false.
!
! Returns:
!   ans : LOGICAL(LGT) - true if `x` lies in the pyramid
!
! Examples
!
! - [test 1](|base|Pyramid/examples/Contains_Point_Pyramid_test_1.F90)
!
! See also: [[Contains_Point_Hexahedron]], [[RefCoord_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION Contains_Point_Pyramid(refelem, xij, x) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference pyramid; its data is not used
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, at least 3 by 5
    REAL(DFP), INTENT(IN) :: x(:)
    !! point to test, at least 3 entries
    LOGICAL(LGT) :: ans
    !! true if `x` lies in the pyramid
  END FUNCTION Contains_Point_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                            Quality_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns a quality measure of a pyramid
!
! Returns the quality measure of a pyramid that `measure` selects.
! Use a member of `QualityMeasure` for `measure`.
! Only the first five columns of `xij` are used.
! The supported measures are:
!
! 1. `QualityMeasure%area`: the volume, as [[Measure_Simplex_Pyramid]]
!    gives it. It is negative for an inverted pyramid.
! 2. `QualityMeasure%maxAngle`: the largest dihedral angle.
! 3. `QualityMeasure%minAngle`: the smallest dihedral angle.
! 4. `QualityMeasure%AngleRatio`: the smallest ratio of a dihedral angle to
!    the same angle of a regular pyramid. This angle is
!    $\arccos(1/\sqrt{3})$ between the base and a triangle, and
!    $\arccos(-1/3)$ between two triangles.
! 5. `QualityMeasure%EdgeRatio`: the shortest edge, divided by the longest
!    edge.
! 6. `QualityMeasure%AspectRatio` (also `Default`): the longest edge times
!    the surface area, divided by $3\sqrt{2}(1 + \sqrt{3})$ times the
!    volume. It is `HUGE` for a pyramid of zero volume.
! 7. `QualityMeasure%ScaledJacobian`: the smallest scaled Jacobian of the
!    four base vertices, at most 1. It is negative if the pyramid is
!    inverted at a base vertex.
!
! A regular pyramid has a square base and eight equal edges. Its ratios
! and its scaled Jacobian are 1.
!
! A dihedral angle is the angle between two faces at their common edge.
! The base can be warped. So the function computes the angles at each base
! vertex, from the three edges that meet there.
! Angles are in radians.
!
! @note
! The angles and the ratios do not detect an inverted pyramid.
! @endnote
!
! @note
! The aspect ratio of a pyramid that is slightly taller than a regular one
! can be a little less than 1.
! @endnote
!
! @note
! `QualityMeasure%RadiusRatio` gives 0, because most
! pyramids have no sphere through all vertices.
! Any other value of `measure` also gives 0.
! @endnote
!
! Changes:
!   - 2026-12-21: Implemented. It returned 0 before.
!
! Returns:
!   ans : REAL(DFP) - the selected quality measure
!
! Formula:
!   $$ \text{AspectRatio} =
!      \frac{h_{\max} S}{3 \sqrt{2} (1 + \sqrt{3}) |V|} $$
!   $$ \text{ScaledJacobian} = \min \left( 1, \sqrt{2} \min_k
!      \frac{(a_k \times b_k) \cdot c_k}{|a_k| |b_k| |c_k|} \right) $$
!
! Here $a_k$, $b_k$ and $c_k$ are the three edges at base vertex $k$.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/Quality_Pyramid_test_1.F90)
!
! See also: [[Measure_Simplex_Pyramid]], [[Quality_Prism]]

INTERFACE
  MODULE FUNCTION Quality_Pyramid(refelem, xij, measure) RESULT(Ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element of the pyramid; the volume and the aspect ratio
    !! use its faces
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! node coordinates, one node per column, at least 3 by 5
    INTEGER(I4B), INTENT(IN) :: measure
    !! quality measure, a member of `QualityMeasure`
    REAL(DFP) :: Ans
    !! quality of the pyramid
  END FUNCTION Quality_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetEdgeConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-08
! summary:  Returns the edge connectivity of a pyramid
!
! Writes the local node numbers of each of the 8 edges into `con`.
! Column `j` holds edge `j`. The first two rows are the vertices. The next
! `order - 1` rows are the nodes inside the edge, from the first to the
! second vertex. The numbers are those of [[EquidistancePoint_Pyramid]].
!
! @note
! The caller must allocate `con` with at least 2 rows and 8 columns.
! The routine writes at most `SIZE(con, 1)` rows. It drops the nodes that
! do not fit. The argument `opt` is not used.
! @endnote
!
! Changes:
!   - 2026-12-23: Uses `order`. It always wrote only the vertices before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/GetEdgeConnectivity_Pyramid_test_1.F90)
!
! See also: [[GetFaceConnectivity_Pyramid]]

INTERFACE
  MODULE PURE SUBROUTINE GetEdgeConnectivity_Pyramid(con, opt, order, &
                                                     nrow, ncol)
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! edge connectivity, one edge per column
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! not used
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! order of the pyramid; default 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow
    !! number of rows written in `con`, `order + 1` or less
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncol
    !! number of columns written in `con`, always 8
  END SUBROUTINE GetEdgeConnectivity_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetFaceConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-08
! summary:  Returns the face connectivity of a pyramid
!
! Writes the local node numbers of the 5 faces into `con`.
! Column `j` holds face `j`. Face 1 is the quadrangle. Faces 2 to 5 are
! triangles. A column holds the vertices, then the nodes inside the edges of
! the face, then the nodes inside the face. The numbers are those of
! [[EquidistancePoint_Pyramid]].
!
! The number of rows is `(order + 1)**2`, the number of nodes of the
! quadrangle. The columns of the triangles are shorter. Their remaining
! entries are 0.
!
! @note
! The caller must allocate `con` with at least 4 rows and 5 columns.
! The routine writes at most `SIZE(con, 1)` rows. It drops the nodes that
! do not fit. With 8 rows and order 2, the result is the connectivity of
! `Pyramid13`.
! @endnote
!
! Changes:
!   - 2026-12-23: Uses `order`. It always wrote only the vertices before.
!   - 2026-12-25: Removed the argument `opt`, which had no effect.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/GetFaceConnectivity_Pyramid_test_1.F90)
!
! See also: [[GetEdgeConnectivity_Pyramid]]

INTERFACE
  MODULE PURE SUBROUTINE GetFaceConnectivity_Pyramid(con, order, nrow, ncol)
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! face connectivity, one face per column
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! order of the pyramid; default 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow
    !! number of rows written in `con`, `(order + 1)**2` or less
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncol
    !! number of columns written in `con`, always 5
  END SUBROUTINE GetFaceConnectivity_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                                          RefCoord_Pyramid
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-09
! summary:  Returns the node coordinates of a reference pyramid
!
! Returns the coordinates of the 5 nodes of the reference pyramid
! `refPyramid`, one node per column.
!
! - `"UNIT"`: the base is the square `[0, 1]` by `[0, 1]` at `z = 0`.
!   The apex is `(0.5, 0.5, 1)`.
! - `"BIUNIT"`: the base is the square `[-1, 1]` by `[-1, 1]` at `z = 0`.
!   The apex is `(0, 0, 1)`.
!
! Node 5 is the apex.
!
! @note
! Only the first letter of `refPyramid` counts, in either case.
! Any letter other than `U` gives the `"BIUNIT"` pyramid.
! @endnote
!
! Changes:
!   - 2026-12-10: Returns the node coordinates instead of zeros
!
! Examples
!
! - [test 1](|base|Pyramid/examples/RefCoord_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/RefCoord_Pyramid_test_2.F90)
!
! See also: [[Initiate_Ref_Pyramid]]

INTERFACE
  MODULE PURE FUNCTION RefCoord_Pyramid(refPyramid) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: refPyramid
    !! name of the reference pyramid, `"UNIT"` or `"BIUNIT"`
    REAL(DFP) :: ans(3, 5)
    !! node coordinates, one node per column
  END FUNCTION RefCoord_Pyramid
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element type of each face of a pyramid
!
! Fills the element type and the number of nodes of all 5 faces.
! Face 1 is a quadrangle and faces 2 to 5 are triangles.
! It writes only the outputs that are present.
!
! - `Pyramid5` has the faces `Quadrangle4` and `Triangle3`.
! - `Pyramid13` has the faces `Quadrangle8` and `Triangle6`.
! - `Pyramid14` has the faces `Quadrangle9` and `Triangle6`.
!
! If `elemType` is absent, the routine uses `Pyramid5`.
! For any other `elemType`, the outputs are 0.
!
! @note
! The argument `opt` is not used.
! @endnote
!
! Changes:
!   - 2026-12-10: Uses `elemType`. It always returned the faces of
!     `Pyramid5` before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/GetFaceElemType_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/GetFaceElemType_Pyramid_test_2.F90)
!   with quadratic pyramids
! - [test 3](|base|Pyramid/examples/GetFaceElemType_Pyramid_test_3.F90)
!   with every face and with unknown types
!
! See also: [[GetFaceElemType_Pyramid2]]

INTERFACE GetFaceElemType_Pyramid
  MODULE PURE SUBROUTINE GetFaceElemType_Pyramid1(elemType, faceElemType, &
                                                  tFaceNodes, opt)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! `Pyramid5`, `Pyramid13` or `Pyramid14`; default `Pyramid5`
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: faceElemType(:)
    !! element type of each face, size at least 5
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: tFaceNodes(:)
    !! number of nodes in each face, size at least 5
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! not used
  END SUBROUTINE GetFaceElemType_Pyramid1
END INTERFACE GetFaceElemType_Pyramid

!----------------------------------------------------------------------------
!                                        GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element type of one face of a pyramid
!
! Returns the element type and the number of nodes of the face
! `localFaceNumber`.
! Face 1 is a quadrangle and faces 2 to 5 are triangles.
! [[GetFaceElemType_Pyramid1]] lists the face types of each pyramid.
!
! For an unknown `elemType` or face number, the outputs are 0.
!
! @note
! The argument `opt` is not used.
! @endnote
!
! Changes:
!   - 2026-12-10: Uses `elemType`. It always returned the faces of
!     `Pyramid5` before.
!
! Examples
!
! - [test 1](|base|Pyramid/examples/GetFaceElemType_Pyramid_test_1.F90)
! - [test 2](|base|Pyramid/examples/GetFaceElemType_Pyramid_test_2.F90)
!   with quadratic pyramids
! - [test 3](|base|Pyramid/examples/GetFaceElemType_Pyramid_test_3.F90)
!   with every face and with unknown types
!
! See also: [[GetFaceElemType_Pyramid1]]

INTERFACE GetFaceElemType_Pyramid
  MODULE PURE SUBROUTINE GetFaceElemType_Pyramid2( &
    elemType, localFaceNumber, faceElemType, tFaceNodes, opt)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! `Pyramid5`, `Pyramid13` or `Pyramid14`
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number, from 1 to 5
    INTEGER(I4B), INTENT(OUT) :: faceElemType
    !! element type of the face
    INTEGER(I4B), INTENT(OUT) :: tFaceNodes
    !! number of nodes in the face
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! not used
  END SUBROUTINE GetFaceElemType_Pyramid2
END INTERFACE GetFaceElemType_Pyramid

END MODULE ReferencePyramid_Method
