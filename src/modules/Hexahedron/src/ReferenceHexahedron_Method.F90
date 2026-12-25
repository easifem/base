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
! summary: This module contains methods for [[ReferenceHexahedron_]]

MODULE ReferenceHexahedron_Method
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
IMPLICIT NONE
PRIVATE
PUBLIC :: Initiate
PUBLIC :: ReferenceHexahedron
PUBLIC :: ReferenceHexahedron_Pointer
PUBLIC :: HighOrderElement_Hexahedron
PUBLIC :: Measure_Simplex_Hexahedron
PUBLIC :: Quality_Hexahedron
PUBLIC :: Volume3D_Hexahedron
PUBLIC :: Contains_Point_Hexahedron
PUBLIC :: GetEdgeConnectivity_Hexahedron
PUBLIC :: GetFaceConnectivity_Hexahedron
PUBLIC :: RefCoord_Hexahedron
PUBLIC :: GetFaceElemType_Hexahedron
PUBLIC :: FacetElements_Hexahedron
PUBLIC :: ElementOrder_Hexahedron
PUBLIC :: ElementType_Hexahedron
PUBLIC :: TotalNodesInElement_Hexahedron
PUBLIC :: TotalEntities_Hexahedron
PUBLIC :: FacetTopology_Hexahedron
PUBLIC :: ElementName_Hexahedron

!----------------------------------------------------------------------------
!                                                               ElementName
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-25
! summary: Returns the name of a hexahedron element type
!
! Returns the name of the element type as a string, for example
! `"Hexahedron8"`. The known types are `Hexahedron8`, `Hexahedron20`,
! `Hexahedron27`, `Hexahedron64` and `Hexahedron125`. For any other
! `elemType` it returns `"NONE"`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/ElementName_Hexahedron_test_1.F90)
!
! See also: [[ElementType_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION ElementName_Hexahedron(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type number
    CHARACTER(:), ALLOCATABLE :: ans
    !! name of the element, or `"NONE"` if the type is unknown
  END FUNCTION ElementName_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                             FacetTopology_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-23
! summary:  Returns the topology of the six faces of a hexahedron
!
! Fills `ans(1:6)`, one entry per face of the hexahedron.
! Each entry gets the node numbers of that face, taken from `nptrs`.
! It also gets the dimension 2 and the element type of the face.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetTopology_Hexahedron_test_1.F90)
!
! See also: [[GetFaceConnectivity_Hexahedron]],
! [[GetFaceElemType_Hexahedron]]

INTERFACE
  MODULE PURE SUBROUTINE FacetTopology_Hexahedron(elemType, nptrs, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! hexahedron element type
    INTEGER(I4B), INTENT(IN) :: nptrs(:)
    !! node numbers of the element, in local node order
    TYPE(ReferenceTopology_), INTENT(INOUT) :: ans(:)
    !! topology of the faces, its size must be at least 6
  END SUBROUTINE FacetTopology_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                   TotalEntities_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the number of points, edges, faces and cells
!
! Returns four counts for a hexahedron.
! The count of points is the number of nodes of `elemType`.
! The counts of edges, faces and cells are always 12, 6 and 1.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/TotalEntities_Hexahedron_test_1.F90)
!
! See also: [[TotalNodesInElement_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION TotalEntities_Hexahedron(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! hexahedron element type
    INTEGER(I4B) :: ans(4)
    !! number of points, edges, faces and cells, in this order
  END FUNCTION TotalEntities_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                            TotalNodesInElement_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the number of nodes in a hexahedron element
!
! Returns 8, 20, 27, 64 or 125 for `Hexahedron8`, `Hexahedron20`,
! `Hexahedron27`, `Hexahedron64` and `Hexahedron125`.
! It returns 0 for any other `elemType`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/TotalNodesInElement_Hexahedron_test_1.F90)
!
! See also: [[TotalEntities_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION TotalNodesInElement_Hexahedron(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type number
    INTEGER(I4B) :: ans
    !! number of nodes, 0 if the type is unknown
  END FUNCTION TotalNodesInElement_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                     ElementType_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the hexahedron element type from its name
!
! Converts a name such as `"Hexahedron27"` to its element type number.
! The known names are `"Hexahedron8"`, `"Hexahedron20"`,
! `"Hexahedron27"`, `"Hexahedron64"` and `"Hexahedron125"`.
! The name `"Hexahedron"` is the same as `"Hexahedron8"`.
! For any other name it returns 0.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/ElementType_Hexahedron_test_1.F90)
!
! See also: [[ElementName_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION ElementType_Hexahedron(elemName) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: elemName
    !! name of the element, case sensitive
    INTEGER(I4B) :: ans
    !! element type number, 0 if the name is unknown
  END FUNCTION ElementType_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                   ElementOrder_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-22
! summary:  Returns the polynomial order of a hexahedron element
!
! Returns 1 for `Hexahedron8`, 2 for `Hexahedron20` and `Hexahedron27`,
! 3 for `Hexahedron64` and 4 for `Hexahedron125`.
! It returns 0 for any other `elemType`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/ElementOrder_Hexahedron_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION ElementOrder_Hexahedron(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type number
    INTEGER(I4B) :: ans
    !! order of the element, 0 if the type is unknown
  END FUNCTION ElementOrder_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                   FacetElements_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-21
! summary:  Returns the six face elements of a reference element
!
! Fills `ans(1:6)` with the quadrangle faces taken from the topology of
! `refelem`. Each face copies `nsd` and the interpolation point type
! from `refelem`. Each face gets its own points, edges and surface
! topology.
!
! Changes:
!   - 2026-12-10: The routine fills all six faces. Before, it filled only
!     the first four.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/FacetElements_Hexahedron_test_1.F90)
! - [test 3](|base|Hexahedron/examples/FacetElements_Hexahedron_test_3.F90)
!   compares each face with the topology of the hexahedron
!
! See also: [[FacetElements_Hexahedron2]]

INTERFACE FacetElements_Hexahedron
  MODULE SUBROUTINE FacetElements_Hexahedron1(refelem, ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference hexahedron element
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! face elements, its size must be at least 6
  END SUBROUTINE FacetElements_Hexahedron1
END INTERFACE FacetElements_Hexahedron

!----------------------------------------------------------------------------
!                                                  FacetElements_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-21
! summary:  Returns the six face elements of a hexahedron type
!
! Fills `ans(1:6)` with the faces of the hexahedron `elemType`.
! Each face has dimension 2 and the same order as the hexahedron.
! The face uses equidistant interpolation points.
! Each face gets its own points, edges and surface topology.
!
! Examples
!
! - [test 2](|base|Hexahedron/examples/FacetElements_Hexahedron_test_2.F90)
!
! See also: [[FacetElements_Hexahedron1]]

INTERFACE FacetElements_Hexahedron
  MODULE SUBROUTINE FacetElements_Hexahedron2(elemType, nsd, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! hexahedron element type
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! face elements, its size must be at least 6
  END SUBROUTINE FacetElements_Hexahedron2
END INTERFACE FacetElements_Hexahedron

!----------------------------------------------------------------------------
!                                                       Initiate@Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Initiates a reference hexahedron with 8 nodes
!
! Builds `obj` as a linear hexahedron of type `Hexahedron8`.
! It sets the coordinates, the entity counts and the topology of the
! points, edges, faces and the cell.
!
! The coordinates come from one of these sources, in this order.
!
! 1. If `xij` is present, the routine copies its first 8 columns.
!    It sets `obj%domainName` to `"UNIT"` or `"BIUNIT"` when they match
!    these domains, and to `"GENERAL"` otherwise. It ignores
!    `domainName`.
! 2. Otherwise, if `domainName` is present, the routine converts it to
!    upper case. For `"UNIT"` and `"BIUNIT"` it sets the coordinates of
!    that domain.
! 3. Otherwise the domain is `"BIUNIT"`.
!
! @note
! For any other `domainName`, and no `xij`, the routine sets
! `obj%domainName` but leaves `obj%xij` unset.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/Initiate_test_1.F90)
!
! See also: [[Reference_Hexahedron]]

INTERFACE Initiate
  MODULE PURE SUBROUTINE Initiate_Ref_Hexahedron(obj, nsd, xij, domainName)
    CLASS(ReferenceHexahedron_), INTENT(INOUT) :: obj
    !! reference hexahedron to build
    INTEGER(I4B), INTENT(IN) :: nsd
    !! number of spatial dimensions
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! nodal coordinates, size (3, 8) at least; the routine reads only
    !! the first 3 rows and 8 columns
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"` or `"BIUNIT"`, default `"BIUNIT"`; ignored if `xij` is
    !! present
  END SUBROUTINE Initiate_Ref_Hexahedron
END INTERFACE Initiate

!----------------------------------------------------------------------------
!                                            ReferenceHexahedron@Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns a reference hexahedron with 8 nodes
!
! Returns a new `ReferenceHexahedron_` object.
! It is the function form of [[Initiate_Ref_Hexahedron]] and takes the
! same arguments and rules.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/ReferenceHexahedron_test_1.F90)
!
! See also: [[Initiate_Ref_Hexahedron]]

INTERFACE ReferenceHexahedron
  MODULE PURE FUNCTION Reference_Hexahedron(nsd, xij, domainName) RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: NSD
    !! number of spatial dimensions
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! nodal coordinates, size (3, 8) at least
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"` or `"BIUNIT"`, default `"BIUNIT"`; ignored if `xij` is
    !! present
    TYPE(ReferenceHexahedron_) :: obj
    !! the reference hexahedron
  END FUNCTION Reference_Hexahedron
END INTERFACE ReferenceHexahedron

!----------------------------------------------------------------------------
!                                   ReferenceHexahedron_Pointer@Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Returns a pointer to a new reference hexahedron
!
! Allocates a new `ReferenceHexahedron_` object and returns a pointer to
! it. It then calls [[Initiate_Ref_Hexahedron]] on the object, with the
! same arguments and rules.
!
! @note
! The caller owns the object. Deallocate the pointer when you no longer
! need it.
! @endnote
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/ReferenceHexahedron_Pointer_test_1.F90)
!
! See also: [[Initiate_Ref_Hexahedron]], [[Reference_Hexahedron]]

INTERFACE ReferenceHexahedron_Pointer
  MODULE FUNCTION Reference_Hexahedron_Pointer(nsd, xij, domainName)  &
    & RESULT(obj)
    INTEGER(I4B), INTENT(IN) :: NSD
    !! number of spatial dimensions
    REAL(DFP), INTENT(IN), OPTIONAL :: xij(:, :)
    !! nodal coordinates, size (3, 8) at least
    CHARACTER(*), OPTIONAL, INTENT(IN) :: domainName
    !! `"UNIT"` or `"BIUNIT"`, default `"BIUNIT"`; ignored if `xij` is
    !! present
    CLASS(ReferenceHexahedron_), POINTER :: obj
    !! pointer to the new reference hexahedron
  END FUNCTION Reference_Hexahedron_Pointer
END INTERFACE ReferenceHexahedron_Pointer

!----------------------------------------------------------------------------
!                                               LagrangeElement@Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Builds a higher-order Lagrange hexahedron from a linear one
!
! Builds `obj` as a hexahedron of polynomial order `order`.
! The routine takes the 8 vertices of `refelem` as the corners.
!
! 1. It clears `obj`.
! 2. It places the nodes with the interpolation points of type `ipType`.
! 3. It copies `domainName`, `nsd` and `xiDimension` from `refelem`.
! 4. It sets the element type, the entity counts and `order`.
! 5. It stores `ipType` in `interpolationPointType`.
! 6. It builds the topology of the points, edges, faces and the cell.
!
! Changes:
!   - 2026-12-10: Stores `ipType` in `obj`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/HighOrderElement_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/HighOrderElement_Hexahedron_test_2.F90)
!   with Gauss-Legendre-Lobatto points
!
! See also: [[GetEdgeConnectivity_Hexahedron]],
! [[GetFaceConnectivity_Hexahedron]]

INTERFACE
  MODULE SUBROUTINE HighOrderElement_Hexahedron(refelem, order, obj, &
    & ipType)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! linear hexahedron; its first 8 coordinates are the corners
    INTEGER(I4B), INTENT(IN) :: order
    !! polynomial order of the new element
    CLASS(ReferenceElement_), INTENT(INOUT) :: obj
    !! the higher-order hexahedron; the routine clears it first
    INTEGER(I4B), INTENT(IN) :: ipType
    !! type of interpolation points
  END SUBROUTINE HighOrderElement_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                 MeasureSimplex@Geometry
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Returns the volume of a hexahedron
!
! Computes the volume of the hexahedron with the vertices `xij`.
! The faces have straight edges. For a high-order element, the routine
! ignores the nodes after the first eight.
!
! Changes:
!   - 2026-12-10: Works for high-order elements; does not use `refelem`.
!
! Returns:
!   Ans : REAL(DFP) - volume of the hexahedron
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/Measure_Simplex_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/Measure_Simplex_Hexahedron_test_2.F90)
!   with a high-order element
!
! See also: [[Volume3D_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION Measure_Simplex_Hexahedron(refelem, xij) RESULT(Ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference hexahedron of any order; the routine does not use it
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates, size (3, 8) at least; the routine uses
    !! rows 1 to 3 and columns 1 to 8
    REAL(DFP) :: Ans
    !! volume
  END FUNCTION Measure_Simplex_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                        Quality_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Returns a quality measure of a hexahedron
!
! Returns the quality measure of a hexahedron that `measure` selects.
! Use a member of `QualityMeasure` for `measure`.
! Only the first eight columns of `xij` are used.
! The supported measures are:
!
! 1. `QualityMeasure%area`: the volume, as [[Measure_Simplex_Hexahedron]]
!    gives it. It is negative for an inverted hexahedron.
! 2. `QualityMeasure%maxAngle`: the largest dihedral angle.
! 3. `QualityMeasure%minAngle`: the smallest dihedral angle.
! 4. `QualityMeasure%AngleRatio`: the smallest dihedral angle, divided by
!    $\pi/2$.
! 5. `QualityMeasure%EdgeRatio`: the shortest edge, divided by the longest
!    edge.
! 6. `QualityMeasure%AspectRatio` (also `Default`): the longest edge times
!    the surface area, divided by 6 times the volume. It is `HUGE` for a
!    hexahedron of zero volume.
! 7. `QualityMeasure%ScaledJacobian`: the smallest scaled Jacobian of the
!    eight vertices. It is negative if the hexahedron is inverted at a
!    vertex.
!
! For a cube, the ratios and the scaled Jacobian are 1.
!
! A dihedral angle is the angle between two faces at their common edge.
! The faces can be warped. So the function computes the angles at each
! vertex, from the three edges that meet there.
! Angles are in radians.
!
! @note
! The angles and the ratios do not detect an inverted hexahedron.
! @endnote
!
! @note
! `QualityMeasure%RadiusRatio` gives 0, because most
! hexahedra have no sphere through all vertices.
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
!   $$ \text{AspectRatio} = \frac{h_{\max} S}{6 |V|} $$
!   $$ \text{ScaledJacobian} = \min_k
!      \frac{(a_k \times b_k) \cdot c_k}{|a_k| |b_k| |c_k|} $$
!
! Here $a_k$, $b_k$ and $c_k$ are the three edges at vertex $k$.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/Quality_Hexahedron_test_1.F90)
!
! See also: [[Measure_Simplex_Hexahedron]], [[Quality_Prism]]

INTERFACE
  MODULE FUNCTION Quality_Hexahedron(refelem, xij, measure) RESULT(Ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference hexahedron; the routine does not use it
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! node coordinates, one node per column, at least 3 by 8
    INTEGER(I4B), INTENT(IN) :: measure
    !! quality measure, a member of `QualityMeasure`
    REAL(DFP) :: Ans
    !! quality of the hexahedron
  END FUNCTION Quality_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                       Volume3D_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-09-27
! summary: Returns the volume of a hexahedron in 3D
!
! Computes the volume of the hexahedron with the vertices `xij`.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/Volume3D_Hexahedron_test_1.F90)
!
! See also: [[Measure_Simplex_Hexahedron]]

INTERFACE
  MODULE PURE SUBROUTINE Volume3D_Hexahedron(xij, ans)
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates, size (3, 8) at least
    REAL(DFP), INTENT(OUT) :: ans
    !! volume
  END SUBROUTINE Volume3D_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                   Contains_Point_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Checks whether a point lies in a hexahedron
!
! Returns true if the point `x` lies in the hexahedron. The vertices are
! the first eight columns of `xij`. The routine ignores the other columns,
! so the edges are straight also for a high-order element. The faces can
! be warped. The hexahedron can have either orientation.
!
! 1. If `x` is outside the bounding box of the vertices, the result is
!    false.
! 2. If the volume is zero, up to the rounding error, the result is false.
! 3. Find the reference coordinates $\xi$ of `x` with Newton iterations,
!    from the centre of the element.
! 4. Move $\xi$ to the nearest point of $[-1, 1]^3$ and map it back. The
!    result is true if this gives `x`.
! 5. If the result is false, repeat steps 3 and 4 once. The new start is
!    halfway from the centre to the vertex nearest to `x`.
!
! The tolerance in steps 1 and 4 is `SQRT(EPSILON(1.0_DFP))`, relative to
! the longest side of the bounding box. Because of this, a point on a face
! is in the hexahedron.
!
! @note
! The hexahedron must be valid: its Jacobian must not change sign. If the
! element is very distorted, the iterations can fail for a point in the
! element. The result is then false.
! @endnote
!
! Returns:
!   ans : LOGICAL(LGT) - true if `x` lies in the hexahedron
!
! Formula:
!   $$ x = \sum_{i=1}^{8} N_i(\xi) x_i, \quad
!      N_i(\xi) = \frac{1}{8} \prod_{k=1}^{3} (1 + \xi_{ki} \xi_k) $$
!
!   Here $\xi_{ki}$ are the coordinates of vertex $i$ of the biunit
!   hexahedron.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/Contains_Point_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/Contains_Point_Hexahedron_test_2.F90)
!   with special cases, such as zero volume
!
! See also: [[RefCoord_Hexahedron]], [[Volume3D_Hexahedron]]

INTERFACE
  MODULE PURE FUNCTION Contains_Point_Hexahedron(refelem, xij, x) &
    RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference hexahedron; its data is not used
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column, at least 3 by 8
    REAL(DFP), INTENT(IN) :: x(:)
    !! point to test, at least 3 entries
    LOGICAL(LGT) :: ans
    !! true if `x` lies in the hexahedron
  END FUNCTION Contains_Point_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetEdgeConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-08
! summary:  Returns the node numbers of the twelve edges of a hexahedron
!
! Fills `con` with the local node numbers of the edges.
! Column `j` holds the nodes of edge `j`.
!
! Rows 1 and 2 hold the two end vertices of the edge.
! Rows 3 to `order + 1` hold the interior nodes of the edge.
! Interior node numbers start after the 8 vertices and run edge by edge.
!
! @note
! The caller must allocate `con` with at least 12 columns and
! `order + 1` rows.
! @endnote
!
! Changes:
!   - 2024-03-22: Shion Shimizu revised the routine
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetEdgeConnectivity_Hexahedron_test_1.F90)
!
! See also: [[GetFaceConnectivity_Hexahedron]]

INTERFACE
  MODULE PURE SUBROUTINE GetEdgeConnectivity_Hexahedron(con, opt, order, &
                                                        nrow, ncol)
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! edge connectivity; column `j` holds the nodes of edge `j`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! 1 for hierarchical, 2 for Lagrangian approximation; the routine
    !! does not use it
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! polynomial order, default 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow
    !! number of rows written in `con`, equal to `order + 1`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncol
    !! number of columns written in `con`, always 12
  END SUBROUTINE GetEdgeConnectivity_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                        GetFaceConnectivity
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-08
! summary:  Returns the node numbers of the six faces of a hexahedron
!
! Fills `con` with the local node numbers of the faces.
! Column `j` holds the nodes of face `j`.
! The faces are in this order: back, front, left, right, bottom, top.
!
! Rows 1 to 4 hold the four vertices of the face.
! The next rows hold the nodes inside the edges of the face.
! The last rows hold the nodes inside the face.
! The nodes of a face have the `VEFC` order of a quadrangle.
! The node numbers are those of the `VEFC` points of
! [[InterpolationPoint_Hexahedron1]].
!
! A face has `(order + 1)**2` nodes.
! The face of `Hexahedron20` has only 8 nodes, because it has no centre.
! Pass `elemType` to select this element. `order` is then 2.
!
! @note
! The caller must allocate `con` with at least 6 columns and 4 rows. If
! `con` has fewer rows than the face has nodes, the routine leaves out
! the last nodes.
! @endnote
!
! Changes:
!   - 2024-03-22: Shion Shimizu revised the routine
!   - 2026-12-10: The routine writes all nodes of the face, for every
!     order. Before, it wrote only the vertices for `order` 3 and above.
!     Added the optional argument `elemType`.
!   - 2026-12-25: Removed the argument `opt`, which had no effect.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetFaceConnectivity_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/GetFaceConnectivity_Hexahedron_test_2.F90)
!   with all faces of order 2
! - [test 3](|base|Hexahedron/examples/GetFaceConnectivity_Hexahedron_test_3.F90)
!   with orders up to 4
! - [test 4](|base|Hexahedron/examples/GetFaceConnectivity_Hexahedron_test_4.F90)
!   with `Hexahedron20`
!
! See also: [[GetEdgeConnectivity_Hexahedron]]

INTERFACE
  MODULE PURE SUBROUTINE GetFaceConnectivity_Hexahedron(con, order, nrow, &
                                                        ncol, elemType)
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! face connectivity; column `j` holds the nodes of face `j`
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: order
    !! polynomial order, default 1
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: nrow
    !! number of rows written in `con`
    INTEGER(I4B), OPTIONAL, INTENT(OUT) :: ncol
    !! number of columns written in `con`, always 6
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! element type of the hexahedron.
    !! Only `Hexahedron20` changes the result.
  END SUBROUTINE GetFaceConnectivity_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                                       RefCoord_Hexahedron
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-07-07
! summary:  Returns the coordinates of a reference hexahedron
!
! Returns the 8 vertex coordinates of the unit or the biunit hexahedron.
! The unit hexahedron is the cube $[0,1]^3$.
! The biunit hexahedron is the cube $[-1,1]^3$.
!
! The routine reads only the first letter of `refHexahedron`, in upper
! or lower case.
!
! If this letter is not `U`, the routine returns the biunit hexahedron.
!
! Changes:
!   - 2026-12-10: Any other name gives the biunit hexahedron.
!
! Returns:
!   ans : REAL(DFP) - vertex coordinates, size (3, 8)
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/RefCoord_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/RefCoord_Hexahedron_test_2.F90)
!   with other names

INTERFACE
  MODULE PURE FUNCTION RefCoord_Hexahedron(refHexahedron) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: refHexahedron
    !! `"UNIT"` or `"BIUNIT"`; any other name means `"BIUNIT"`
    REAL(DFP) :: ans(3, 8)
    !! vertex coordinates; each column is one vertex
  END FUNCTION RefCoord_Hexahedron
END INTERFACE

!----------------------------------------------------------------------------
!                                        GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element type of each face of a hexahedron
!
! Returns the quadrangle type of the six faces and their number of
! nodes. Each output is optional. The routine fills only those you pass.
! All faces have the same type, which follows from `elemType`.
!
! | `elemType`      | `faceElemType` | `tFaceNodes` |
! | --------------- | -------------- | ------------ |
! | `Hexahedron8`   | `Quadrangle4`  | 4            |
! | `Hexahedron20`  | `Quadrangle8`  | 8            |
! | `Hexahedron27`  | `Quadrangle9`  | 9            |
! | `Hexahedron64`  | `Quadrangle16` | 16           |
! | `Hexahedron125` | `Quadrangle25` | 25           |
!
! @note
! For any other `elemType`, the outputs are 0.
! @endnote
!
! Changes:
!   - 2026-12-10: Added `Hexahedron125`. The outputs are 0 for an unknown
!     `elemType`. Before, they stayed unchanged.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetFaceElemType_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/GetFaceElemType_Hexahedron_test_2.F90)
!   with `Hexahedron125` and an unknown element type
!
! See also: [[GetFaceElemType_Hexahedron2]]

INTERFACE GetFaceElemType_Hexahedron
  MODULE PURE SUBROUTINE GetFaceElemType_Hexahedron1(elemType, faceElemType, &
                                                     tFaceNodes, opt)
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: elemType
    !! element type of the hexahedron, default `Hexahedron8`
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: faceElemType(:)
    !! element type of each face; the routine sets entries 1 to 6
    INTEGER(I4B), OPTIONAL, INTENT(INOUT) :: tFaceNodes(:)
    !! number of nodes in each face; the routine sets entries 1 to 6
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! 1 for hierarchical, 2 for Lagrangian approximation; the routine
    !! does not use it
  END SUBROUTINE GetFaceElemType_Hexahedron1
END INTERFACE GetFaceElemType_Hexahedron

!----------------------------------------------------------------------------
!                                            GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element type of one face of a hexahedron
!
! Returns the quadrangle type of a face and its number of nodes.
! All faces of a hexahedron have the same type.
! The type follows from `elemType`.
!
! | `elemType`      | `faceElemType` | `tFaceNodes` |
! | --------------- | -------------- | ------------ |
! | `Hexahedron8`   | `Quadrangle4`  | 4            |
! | `Hexahedron20`  | `Quadrangle8`  | 8            |
! | `Hexahedron27`  | `Quadrangle9`  | 9            |
! | `Hexahedron64`  | `Quadrangle16` | 16           |
! | `Hexahedron125` | `Quadrangle25` | 25           |
!
! @note
! For any other `elemType`, the outputs are 0.
! @endnote
!
! Changes:
!   - 2026-12-10: Added `Hexahedron125`. The outputs are 0 for an unknown
!     `elemType`. Before, they stayed unchanged.
!
! Examples
!
! - [test 1](|base|Hexahedron/examples/GetFaceElemType_Hexahedron_test_1.F90)
! - [test 2](|base|Hexahedron/examples/GetFaceElemType_Hexahedron_test_2.F90)
!   with `Hexahedron125` and an unknown element type
!
! See also: [[GetFaceElemType_Hexahedron1]]

INTERFACE GetFaceElemType_Hexahedron
  MODULE PURE SUBROUTINE GetFaceElemType_Hexahedron2( &
    elemType, localFaceNumber, faceElemType, tFaceNodes, opt)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type of the hexahedron
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number; the routine does not use it
    INTEGER(I4B), INTENT(OUT) :: faceElemType
    !! element type of the face
    INTEGER(I4B), INTENT(OUT) :: tFaceNodes
    !! number of nodes in the face
    INTEGER(I4B), OPTIONAL, INTENT(IN) :: opt
    !! 1 for hierarchical, 2 for Lagrangian approximation; the routine
    !! does not use it
  END SUBROUTINE GetFaceElemType_Hexahedron2
END INTERFACE GetFaceElemType_Hexahedron

END MODULE ReferenceHexahedron_Method
