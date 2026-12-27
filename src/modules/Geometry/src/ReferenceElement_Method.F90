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
! date: 1 March 2021
! summary: This submodule contains method for [[ReferenceElement_]]

MODULE ReferenceElement_Method
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTopology_
USE GlobalData, ONLY: DFP, I4B, LGT
USE GlobalData, ONLY: INT8
USE String_Class, ONLY: String
IMPLICIT NONE

PRIVATE

PUBLIC :: Display
PUBLIC :: MdEncode
PUBLIC :: ReactEncode
PUBLIC :: ReferenceTopology
PUBLIC :: DEALLOCATE
PUBLIC :: OPERATOR(.NNE.)
PUBLIC :: Initiate
PUBLIC :: ASSIGNMENT(=)
PUBLIC :: ReferenceElement_Pointer
PUBLIC :: GetConnectivity
PUBLIC :: ElementType
PUBLIC :: ElementName
PUBLIC :: TotalNodesInElement
PUBLIC :: ElementOrder
PUBLIC :: OPERATOR(.order.)
PUBLIC :: XiDimension
PUBLIC :: IsVolume
PUBLIC :: IsSurface
PUBLIC :: IsLine
PUBLIC :: IsPoint
PUBLIC :: IsTriangle
PUBLIC :: IsQuadrangle
PUBLIC :: IsTetrahedron
PUBLIC :: IsHexahedron
PUBLIC :: IsPrism
PUBLIC :: IsPyramid
PUBLIC :: IsSerendipityElement
PUBLIC :: ElementTopology
PUBLIC :: OPERATOR(.topology.)
PUBLIC :: FacetMatrix
PUBLIC :: GetFacetElements
PUBLIC :: LocalNodeCoord
PUBLIC :: MeasureSimplex
PUBLIC :: ElementQuality
PUBLIC :: ContainsPoint
PUBLIC :: TotalEntities
PUBLIC :: GetFacetTopology
PUBLIC :: GetVTKElementType
PUBLIC :: GetVTKElementType_
PUBLIC :: GetVTKElementTypeFromTopology_
PUBLIC :: GetEdgeConnectivity
PUBLIC :: GetFaceConnectivity
PUBLIC :: GetTotalNodes
PUBLIC :: GetTotalEdges
PUBLIC :: GetTotalFaces
PUBLIC :: GetTotalCells
PUBLIC :: RefElemGetGeoParam
PUBLIC :: GetFaceElemType
PUBLIC :: GetElementIndex
PUBLIC :: FaceToCellCoord_
PUBLIC :: FaceLocalToCanonical_
PUBLIC :: FaceCanonicalToLocal_
PUBLIC :: Reallocate
PUBLIC :: RefTopoReallocate
PUBLIC :: RefCoord
PUBLIC :: RefCoord_

!----------------------------------------------------------------------------
!                                                                 RefCoord
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-03
! summary:  Returns the coordinates of the reference element
!
! Returns the vertex coordinates of the reference element of type
! `elemType`. Each column holds the coordinates of one vertex.
!
! A point gives a 3 by 1 array of zeros. Other topologies give one row
! per spatial dimension.
!
! If `elemType` is not a valid element type, `ans` stays unallocated.
!
! Returns:
!   ans : REAL(DFP) - vertex coordinates, one vertex per column
!
! Examples
!
! - [test 1](|base|Geometry/examples/RefCoord_test_1.F90)
!
! See also: [[RefCoord_]]

INTERFACE
  MODULE PURE FUNCTION RefCoord(elemType, refElem) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    CHARACTER(*), INTENT(IN) :: refElem
    !! type of the reference element, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), ALLOCATABLE :: ans(:, :)
    !! vertex coordinates, one vertex per column
  END FUNCTION RefCoord
END INTERFACE

!----------------------------------------------------------------------------
!                                                   RefCoord_@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-03
! summary:  Returns the coordinates of the reference element
!
! Writes the vertex coordinates of the reference element of type
! `elemType` into `ans`. Each column holds the coordinates of one vertex.
! The routine does not allocate `ans`.
!
! It writes only the block `ans(1:nrow, 1:ncol)`.
! If `elemType` is not a valid element type, it sets `nrow` and `ncol`
! to 0.
!
! @note
! `ans` must be at least `nrow` by `ncol`. The largest case is 3 by 8
! for a hexahedron.
! @endnote
!
! Examples
!
! - [test 1](|base|Geometry/examples/RefCoord_test_1.F90)
!
! See also: [[RefCoord]]

INTERFACE
  MODULE PURE SUBROUTINE RefCoord_(elemType, refElem, ans, nrow, ncol)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    CHARACTER(*), INTENT(IN) :: refElem
    !! type of the reference element, `"UNIT"` or `"BIUNIT"`
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! vertex coordinates, one vertex per column
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written to `ans`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written to `ans`
  END SUBROUTINE RefCoord_
END INTERFACE

!----------------------------------------------------------------------------
!                                         GetElementIndex@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2024-03-19
! summary:  Returns the index of the topology of an element type
!
! Returns a number between 1 and 8 that identifies the topology of
! `elemType`. For example, `Triangle6` and `Triangle3` both give 3.
! It returns 0 for an invalid element type.
!
! The index of each topology is
!
! - Point: 1
! - Line: 2
! - Triangle: 3
! - Quadrangle: 4
! - Tetrahedron: 5
! - Hexahedron: 6
! - Prism: 7
! - Pyramid: 8
!
! Returns:
!   ans : INTEGER(I4B) - topology index, 0 if `elemType` is invalid
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetElementIndex_test_1.F90)

INTERFACE
  MODULE PURE FUNCTION GetElementIndex(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! topology index
  END FUNCTION GetElementIndex
END INTERFACE

!----------------------------------------------------------------------------
!                                         RefElemGetGeoParam@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-09
! summary:  Returns the geometry parameters of an element type
!
! Returns the counts and connectivity of an element type.
! Every output is optional. Ask only for the ones you need.
!
! The counts are the number of nodes, edges, faces and cells.
! The connectivity covers the edges and the faces.
! The routine can also return the element type and node count of each face.
!
! The number of cells is always 1.
! For a line, the number of edges is 0 and the number of faces is 2.
! For a point, the number of edges and faces is 0. The routine leaves the
! connectivity and face arrays unchanged.
!
! If `elemType` is not a valid element type, the routine sets the
! other outputs to 0.
!
! Changes:
!   - 2026-12-11: A point has no faces
!   - 2026-12-25: Removed the argument `faceOpt`, which had no effect.
!   - 2026-12-25: Removed the argument `edgeOpt`. The edges are those of
!     `edgeOpt = 1`, the old default.
!
! Examples
!
! - [test 1](|base|Geometry/examples/RefElemGetGeoParam_test_1.F90)
! - [test 2](|base|Geometry/examples/RefElemGetGeoParam_test_2.F90)
!
! See also: [[GetTotalNodes1]], [[GetTotalEdges1]],
! [[GetEdgeConnectivity1]], [[GetFaceConnectivity1]],
! [[GetFaceElemType1]]

INTERFACE RefElemGetGeoParam
  MODULE PURE SUBROUTINE RefElemGetGeoParam1(elemType, tNodes, tEdges, &
                                             tFaces, tCells, edgeCon, &
                                             faceCon, faceElemType, &
                                             tFaceNodes, order)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tNodes
    !! total number of nodes
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tEdges
    !! total number of edges
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tFaces
    !! total number of faces
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tCells
    !! total number of cells, always 1
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: edgeCon(:, :)
    !! edge connectivity, column `j` holds the nodes of edge `j`.
    !! The caller must allocate it.
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: faceCon(:, :)
    !! face connectivity, column `j` holds the nodes of face `j`.
    !! The caller must allocate it.
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: faceElemType(:)
    !! element type of each face
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tFaceNodes(:)
    !! total number of nodes in each face
    INTEGER(I4B), INTENT(IN), OPTIONAL :: order
    !! order of the element
  END SUBROUTINE RefElemGetGeoParam1
END INTERFACE RefElemGetGeoParam

!----------------------------------------------------------------------------
!                                             GetTotalEdges@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-14
! summary:  Returns the number of edges in the element
!
! Returns the number of edges of the element type `elemType`.
! A point or a line has no edges, so it returns 0.
! It also returns 0 for an invalid element type.
!
! Returns:
!   ans : INTEGER(I4B) - total number of edges
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetTotalEdges_test_1.F90)
!
! See also: [[RefElemGetGeoParam1]]

INTERFACE GetTotalEdges
  MODULE PURE FUNCTION GetTotalEdges1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! total number of edges
  END FUNCTION GetTotalEdges1
END INTERFACE GetTotalEdges

!----------------------------------------------------------------------------
!                                        GetEdgeConnectivity@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-07
! summary:  Returns the edge connectivity of the element
!
! Fills `con` with the local node numbers of each edge of the element
! `elemType`. Column `j` of `con` holds the nodes of edge `j`.
!
! If `elemType` is not a valid element type, it sets `nrow` and `ncol`
! to 0 and leaves `con` unchanged.
!
! @note
! The caller must allocate `con` large enough for all edges.
! @endnote
!
! @note
! For a triangle and a quadrangle, the order of the edges is not the order
! of the faces. To get the order of the faces, call
! [[GetFaceConnectivity1]].
! @endnote
!
! Changes:
!   - 2026-12-25: Removed the argument `opt`. The result is the one of
!     `opt = 1`, the old default.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetEdgeConnectivity_test_1.F90)
! - [test 2](|base|Geometry/examples/GetEdgeConnectivity_test_2.F90)
!
! See also: [[GetFaceConnectivity1]], [[GetTotalEdges1]]

INTERFACE GetEdgeConnectivity
  MODULE PURE SUBROUTINE GetEdgeConnectivity1(elemType, con, order, nrow, &
                                              ncol)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! edge connectivity.
    !! Column `j` holds the local node numbers of edge `j`.
    !! The caller must allocate it.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: order
    !! order of the element
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: nrow
    !! number of rows written to `con`
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: ncol
    !! number of columns written to `con`
  END SUBROUTINE GetEdgeConnectivity1
END INTERFACE GetEdgeConnectivity

!----------------------------------------------------------------------------
!                                        GetFaceConnectivity@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-07
! summary:  Returns the face connectivity of the element
!
! Fills `con` with the local node numbers of each face of the element
! `elemType`. Column `j` of `con` holds the nodes of face `j`.
!
! If `elemType` is not a valid element type, it sets `nrow` and `ncol`
! to 0 and leaves `con` unchanged.
!
! @note
! The caller must allocate `con` large enough for all faces.
! @endnote
!
! Changes:
!   - 2026-12-25: Removed the argument `opt`, which had no effect.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetFaceConnectivity_test_1.F90)
! - [test 2](|base|Geometry/examples/GetFaceConnectivity_test_2.F90)
!
! See also: [[GetEdgeConnectivity1]], [[GetFaceElemType1]]

INTERFACE GetFaceConnectivity
  MODULE PURE SUBROUTINE GetFaceConnectivity1(elemType, con, order, nrow, &
                                              ncol)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(INOUT) :: con(:, :)
    !! face connectivity.
    !! Column `j` holds the local node numbers of face `j`.
    !! The caller must allocate it.
    INTEGER(I4B), INTENT(IN), OPTIONAL :: order
    !! order of the element
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: nrow
    !! number of rows written to `con`
    INTEGER(I4B), INTENT(OUT), OPTIONAL :: ncol
    !! number of columns written to `con`
  END SUBROUTINE GetFaceConnectivity1
END INTERFACE GetFaceConnectivity

!----------------------------------------------------------------------------
!                                           GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element type of each face
!
! Fills `faceElemType` with the element type of every face of the
! element `elemType`. It can also return the number of nodes of each face.
!
! If `elemType` is not a valid element type, the arrays stay unchanged.
!
! @note
! The caller must allocate `faceElemType` and `tFaceNodes` with at least
! one entry per face.
! @endnote
!
! Changes:
!   - 2026-12-25: Removed the argument `opt`, which had no effect.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetFaceElemType_test_1.F90)
!
! See also: [[GetFaceElemType2]], [[GetTotalFaces]]

INTERFACE GetFaceElemType
  MODULE PURE SUBROUTINE GetFaceElemType1(elemType, faceElemType, tFaceNodes)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(INOUT) :: faceElemType(:)
    !! element type of each face
    INTEGER(I4B), INTENT(INOUT), OPTIONAL :: tFaceNodes(:)
    !! total number of nodes in each face
  END SUBROUTINE GetFaceElemType1
END INTERFACE GetFaceElemType

!----------------------------------------------------------------------------
!                                           GetFaceElemType@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-11
! summary:  Returns the element type of one face
!
! Returns the element type and the number of nodes of the face
! `localFaceNumber` of the element `elemType`.
!
! If `elemType` is not a valid element type, both outputs are 0.
!
! Changes:
!   - 2026-12-25: Removed the argument `opt`, which had no effect.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetFaceElemType_test_1.F90)
!
! See also: [[GetFaceElemType1]]

INTERFACE GetFaceElemType
  MODULE PURE SUBROUTINE GetFaceElemType2(elemType, localFaceNumber, &
                                          faceElemType, tFaceNodes)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number
    INTEGER(I4B), INTENT(OUT) :: faceElemType
    !! element type of the face
    INTEGER(I4B), INTENT(OUT) :: tFaceNodes
    !! total number of nodes in the face
  END SUBROUTINE GetFaceElemType2
END INTERFACE GetFaceElemType

!----------------------------------------------------------------------------
!                                             GetTotalNodes@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-14
! summary:  Returns the number of nodes in the element
!
! Returns the total number of nodes of the element type `elemType`.
! If `elemType` is not a valid element type, it returns 0.
!
! Returns:
!   ans : INTEGER(I4B) - total number of nodes
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetTotalNodes_test_1.F90)
!
! See also: [[RefElemGetGeoParam1]]

INTERFACE GetTotalNodes
  MODULE PURE FUNCTION GetTotalNodes1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! total number of nodes
  END FUNCTION GetTotalNodes1
END INTERFACE GetTotalNodes

!----------------------------------------------------------------------------
!                                             GetTotalNodes@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-10-27
! summary: Returns number of nodes from topology name and order
!
! Returns the number of nodes of a Lagrange element.
! The inputs are the topology `topoName` and the `order` of the element.
!
! The topology is one of the values in `TypeElemNameOpt`. These are
! `point`, `line`, `triangle`, `quadrangle`, `tetrahedron`,
! `hexahedron`, `prism` and `pyramid`.
!
! A point always has 1 node. An unknown topology gives 0.
!
! Returns:
!   ans : INTEGER(I4B) - total number of nodes
!
! Formula:
!   With $p$ the order:
!   $$N_{line} = p+1, \quad N_{tri} = \frac{(p+1)(p+2)}{2},
!   \quad N_{quad} = (p+1)^2$$
!   $$N_{tet} = \frac{(p+1)(p+2)(p+3)}{6}, \quad N_{hex} = (p+1)^3$$
!   $$N_{prism} = \frac{(p+1)^2(p+2)}{2}, \quad
!   N_{pyr} = \frac{(p+1)(p+2)(2p+3)}{6}$$
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetTotalNodes_test_1.F90)

INTERFACE GetTotalNodes
  MODULE PURE FUNCTION GetTotalNodes2(topoName, order) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: topoName
    !! topology, for example `TypeElemNameOpt%triangle`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the element
    INTEGER(I4B) :: ans
    !! total number of nodes, 0 for an unknown topology
  END FUNCTION GetTotalNodes2
END INTERFACE GetTotalNodes

!----------------------------------------------------------------------------
!                                             GetTotalFaces@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-14
! summary:  Returns number of faces in the element
!
! Returns the number of faces of the element type `elemType`.
! A face of a volume element is a surface. A face of a surface element
! is an edge. A line has 2 faces, its end points. A point has no faces.
!
! Changes:
!   - 2026-12-11: A point has no faces
!
! Returns:
!   ans : INTEGER(I4B) - total number of faces
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetTotalFaces_test_1.F90)
! - [test 2](|base|Geometry/examples/GetTotalFaces_test_2.F90)
!
! See also: [[RefElemGetGeoParam1]]

INTERFACE GetTotalFaces
  MODULE PURE FUNCTION GetTotalFaces1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! total number of faces
  END FUNCTION GetTotalFaces1
END INTERFACE GetTotalFaces

!----------------------------------------------------------------------------
!                                             GetTotalCells@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-08-14
! summary:  Returns number of cells in the element
!
! Returns the number of cells of the element type `elemType`.
! A reference element is a single cell, so the result is 1.
!
! Returns:
!   ans : INTEGER(I4B) - total number of cells
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetTotalCells_test_1.F90)
!
! See also: [[RefElemGetGeoParam1]]

INTERFACE GetTotalCells
  MODULE PURE FUNCTION GetTotalCells1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! total number of cells, always 1
  END FUNCTION GetTotalCells1
END INTERFACE GetTotalCells

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Display the ReferenceElement
!
! Prints the message `msg`, then the contents of `obj`.
! These are the domain name, element type, dimensions, order, entity
! counts, node coordinates and the topology of each entity.
! An array that is not allocated prints as `NOT ALLOCATED`.
!
! Examples
!
! - [test 1](|base|Geometry/examples/Display_test_1.F90)
! - [test 2](|base|Geometry/examples/Display_test_2.F90)
!
! See also: [[refelem_MdEncode]]

INTERFACE Display
  MODULE SUBROUTINE refelem_Display(obj, msg, unitno)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the element
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number to write to, `Display` picks its default if absent
  END SUBROUTINE refelem_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Markdown encoding of reference element
!
! Returns the reference element as Markdown text.
! The text starts with a table of the element type, dimensions and
! entity counts. A table of the nodal coordinates follows.
! The text ends with the topology of each point, line, surface and
! volume.
! The text holds `NOT ALLOCATED` for an array that is not allocated.
!
! Returns:
!   ans : TYPE(String) - Markdown text
!
! Examples
!
! - [test 1](|base|Geometry/examples/MdEncode_test_1.F90)
! - [test 2](|base|Geometry/examples/MdEncode_test_2.F90)
!
! See also: [[refelem_ReactEncode]]

INTERFACE MdEncode
  MODULE FUNCTION refelem_MdEncode(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element to encode
    TYPE(String) :: ans
    !! Markdown text
  END FUNCTION refelem_MdEncode
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Returns react element for reference element
!
! Returns the reference element as text for a React page.
! The content is the same as [[refelem_MdEncode]].
! React tabs hold each group of entities.
!
! Returns:
!   ans : TYPE(String) - React text
!
! Examples
!
! - [test 1](|base|Geometry/examples/ReactEncode_test_1.F90)
! - [test 2](|base|Geometry/examples/ReactEncode_test_2.F90)
!
! See also: [[refelem_MdEncode]]

INTERFACE ReactEncode
  MODULE FUNCTION refelem_ReactEncode(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element to encode
    TYPE(String) :: ans
    !! React text
  END FUNCTION refelem_ReactEncode
END INTERFACE ReactEncode

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Display reference topology
!
! Prints the message `msg`, then the element type, the dimension
! and the node numbers `nptrs` of `obj`.
! It prints `NOT ALLOCATED` if `nptrs` is not allocated.
!
! Examples
!
! - [test 1](|base|Geometry/examples/Display_test_1.F90)
! - [test 2](|base|Geometry/examples/Display_test_2.F90)
!
! See also: [[reftopo_MdEncode]]

INTERFACE Display
  MODULE SUBROUTINE reftopo_Display(obj, msg, unitno)
    CLASS(ReferenceTopology_), INTENT(IN) :: obj
    !! reference topology to print
    CHARACTER(*), INTENT(IN) :: msg
    !! message printed before the topology
    INTEGER(I4B), INTENT(IN), OPTIONAL :: unitno
    !! unit number to write to, `Display` picks its default if absent
  END SUBROUTINE reftopo_Display
END INTERFACE Display

!----------------------------------------------------------------------------
!                                                         Display@IOMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-20
! summary: Markdown encoding of reference topology
!
! Returns the reference topology as a Markdown table.
! The table lists the element type, the dimension and the node
! numbers `nptrs`.
!
! Returns:
!   ans : TYPE(String) - Markdown text
!
! Examples
!
! - [test 1](|base|Geometry/examples/MdEncode_test_1.F90)
!
! See also: [[reftopo_Display]]

INTERFACE MdEncode
  MODULE FUNCTION reftopo_MdEncode(obj) RESULT(ans)
    CLASS(ReferenceTopology_), INTENT(IN) :: obj
    !! reference topology to encode
    TYPE(String) :: ans
    !! Markdown text
  END FUNCTION reftopo_MdEncode
END INTERFACE MdEncode

!----------------------------------------------------------------------------
!                                     ReferenceTopology@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: This function returns the instance of [[ReferenceTopology_]]
!
! Returns a [[ReferenceTopology_]] built from the node numbers `nptrs`
! and the element type `name`. The function derives `xiDimension` from
! `name`.
!
! The possible values of `name` are
!
! - `Line, Line2, Line3, Line4, Line5, Line6`
! - `Triangle, Triangle3, Triangle6, Triangle9, Triangle10, Triangle12,
! Triangl15a, Triangl15b, Triangl15, Triangl21`
! - `Quadrangle, Quadrangle4, Quadrangle9, Quadrangle8`
! - `Tetrahedron, Tetrahedron4, Tetrahedron10, Tetrahedron20, Tetrahedron35,
! Tetrahedron56`
! - `Hexahedron, Hexahedron8, Hexahedron27, Hexahedron20, Hexahedron64,
! Hexahedron125`
! - `Prism, Prism6, Prism15, Prism18`
! - `Pyramid, Pyramid5, Pyramid14, Pyramid13`
! - `Point, Point1`
!
! Returns:
!   obj : `ReferenceTopology_` - the new topology
!
! Examples
!
! - [test 1](|base|Geometry/examples/ReferenceTopology_test_1.F90)

INTERFACE ReferenceTopology
  MODULE PURE FUNCTION refelem_ReferenceTopology(nptrs, name) RESULT(obj)
    TYPE(ReferenceTopology_) :: obj
    !! the new topology
    INTEGER(I4B), INTENT(IN) :: nptrs(:)
    !! node numbers, copied to `obj%nptrs`
    INTEGER(I4B), INTENT(IN) :: name
    !! element type, for example `Triangle3`
  END FUNCTION refelem_ReferenceTopology
END INTERFACE ReferenceTopology

!----------------------------------------------------------------------------
!                                            Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: This subroutine resets the instance of [[ReferenceTopology_]]
!
! Frees `obj%nptrs` and sets `obj%name` and `obj%xiDimension` to 0.
!
! Examples
!
! - [test 1](|base|Geometry/examples/Deallocate_test_1.F90)
!
! See also: [[refelem_ReferenceTopology]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE refelem_Deallocate1(obj)
    CLASS(ReferenceTopology_), INTENT(INOUT) :: obj
    !! topology to reset
  END SUBROUTINE refelem_Deallocate1
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                            Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-24
! summary: Deallocates a vector of reference topologies
!
! Resets each entry of `obj`, then deallocates `obj`.
! If `obj` is not allocated, the routine does nothing.
!
! Examples
!
! - [test 1](|base|Geometry/examples/Deallocate_test_1.F90)
!
! See also: [[RefTopoReallocate]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE RefTopoDeallocate(obj)
    TYPE(ReferenceTopology_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of topologies to free
  END SUBROUTINE RefTopoDeallocate
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                            Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-24
! summary: Reallocates a vector of reference topologies
!
! Gives `obj` the size `n`.
! If `obj` is not allocated, the routine allocates it.
! Otherwise it resets each existing entry.
! It then reallocates `obj` only when its size differs from `n`.
!
! Examples
!
! - [test 1](|base|Geometry/examples/Reallocate_test_1.F90)
!
! See also: [[RefTopoDeallocate]]

INTERFACE Reallocate
  MODULE PURE SUBROUTINE RefTopoReallocate(obj, n)
    TYPE(ReferenceTopology_), ALLOCATABLE, INTENT(INOUT) :: obj(:)
    !! vector of topologies
    INTEGER(I4B), INTENT(IN) :: n
    !! new size of `obj`
  END SUBROUTINE RefTopoReallocate
END INTERFACE Reallocate

!----------------------------------------------------------------------------
!                                            Deallocate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Resets a [[ReferenceElement_]]
!
! Frees the data stored in `obj`.
! The domain name becomes `"GENERAL"`. The interpolation point type
! becomes `Equidistance`. The entity counts, dimensions, order and
! element type become 0.
!
! The routine deallocates `obj%topology` and `obj%xiJ`.
! It also nullifies `obj%highOrderElement` and does not free its target.
!
! Examples
!
! - [test 1](|base|Geometry/examples/Deallocate_test_1.F90)
!
! See also: [[refelem_Deallocate1]]

INTERFACE DEALLOCATE
  MODULE PURE SUBROUTINE refelem_Deallocate2(obj)
    CLASS(ReferenceElement_), INTENT(INOUT) :: obj
    !! reference element to reset
  END SUBROUTINE refelem_Deallocate2
END INTERFACE DEALLOCATE

!----------------------------------------------------------------------------
!                                                     NNE@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns the total number of nodes in the reference topology
!
! Returns the size of `obj%nptrs`.
! If `obj%nptrs` is not allocated, the result is 0.
! The generic name `TotalNodesInElement` calls the same function.
!
! Returns:
!   ans : INTEGER(I4B) - total number of nodes
!
! Examples
!
! - [test 1](|base|Geometry/examples/TotalNodesInElement_test_1.F90)
!
! See also: [[refelem_NNE2]]

INTERFACE OPERATOR(.NNE.)
  MODULE PURE FUNCTION refelem_NNE1(obj) RESULT(ans)
    CLASS(ReferenceTopology_), INTENT(IN) :: obj
    !! reference topology
    INTEGER(I4B) :: ans
    !! total number of nodes
  END FUNCTION refelem_NNE1
END INTERFACE OPERATOR(.NNE.)

INTERFACE TotalNodesInElement
  MODULE PROCEDURE refelem_NNE1
END INTERFACE TotalNodesInElement

!----------------------------------------------------------------------------
!                                                    NNE@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-01
! summary: Returns the total number of nodes in the reference element
!
! Returns the number of node coordinates stored in `obj%xiJ`.
! If `obj%xiJ` is not allocated, the result is 0.
! The generic name `TotalNodesInElement` calls the same function.
!
! Returns:
!   ans : INTEGER(I4B) - total number of nodes
!
! Examples
!
! - [test 1](|base|Geometry/examples/TotalNodesInElement_test_1.F90)
!
! See also: [[refelem_NNE1]]

INTERFACE OPERATOR(.NNE.)
  MODULE PURE FUNCTION refelem_NNE2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! total number of nodes
  END FUNCTION refelem_NNE2
END INTERFACE OPERATOR(.NNE.)

INTERFACE TotalNodesInElement
  MODULE PROCEDURE refelem_NNE2
END INTERFACE TotalNodesInElement

!----------------------------------------------------------------------------
!                                               Initiate@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-03-02
! summary: Copies one reference element into another
!
! Copies the contents of `anotherobj` into `obj`.
! The copy covers the domain name, entity counts, dimensions, order,
! element type, interpolation point type, node coordinates and
! topology.
!
! The same routine defines the assignment `obj = anotherobj`.
!
! @note
! The component `highOrderElement` is a pointer. The copy points to
! the same target as `anotherobj`.
! @endnote
!
! If `xiJ` or `topology` is not allocated in `anotherobj`, the routine
! deallocates it in `obj`.
!
! Changes:
!   - 2026-12-11: `obj` no longer keeps its old `xiJ` and `topology`
!
! Examples
!
! - [test 1](|base|Geometry/examples/Initiate_test_1.F90)
! - [test 2](|base|Geometry/examples/Initiate_test_2.F90)

INTERFACE Initiate
  MODULE PURE SUBROUTINE refelem_Initiate1(obj, anotherobj)
    CLASS(ReferenceElement_), INTENT(INOUT) :: obj
    !! copy of the reference element
    CLASS(ReferenceElement_), INTENT(IN) :: anotherobj
    !! reference element to copy
  END SUBROUTINE refelem_Initiate1
END INTERFACE Initiate

INTERFACE ASSIGNMENT(=)
  MODULE PROCEDURE refelem_Initiate1
END INTERFACE

!----------------------------------------------------------------------------
!                               ReferenceElement_Pointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns a pointer to a new reference element
!
! Builds a reference element from its dimension `xidim` and its
! element type `elemType`. The family of the element follows from
! `xidim` and `elemType`: point, line, triangle, quadrangle,
! tetrahedron, hexahedron, prism or pyramid.
!
! The order of the element comes from `elemType`. For an order above
! 1, the function builds the high order element with the
! interpolation point type `ipType`. The function stores `ipType` in
! the result.
!
! The function returns a null pointer in these cases:
!
! - `xidim` is not 0, 1, 2 or 3.
! - `elemType` does not match `xidim`. If `xidim` is 0, the function
!   ignores `elemType`.
! - The library cannot build the high order element. This includes all
!   incomplete elements, such as `Quadrangle8`, `Hexahedron20` and
!   `Prism15`.
!
! A debug build also prints an error message.
!
! Changes:
!   - 2026-12-21: The result for an incomplete element is null. Before,
!     it was the complete element, such as `Hexahedron27` for
!     `Hexahedron20`.
!
! @note
! The caller owns the returned pointer and must free it.
! @endnote
!
! Examples
!
! - [test 1](|base|Geometry/examples/ReferenceElement_Pointer_test_1.F90)
! - [test 2](|base|Geometry/examples/ReferenceElement_Pointer_test_2.F90)
!
! See also: [[refelem_Constructor_2]]

INTERFACE ReferenceElement_Pointer
  MODULE FUNCTION refelem_Constructor_1(xidim, nsd, elemType, &
                                        ipType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: xidim
    !! dimension of the element, from 0 to 3
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(IN) :: ipType
    !! interpolation point type
    CLASS(ReferenceElement_), POINTER :: ans
    !! pointer to the new reference element, null if not supported
  END FUNCTION refelem_Constructor_1
END INTERFACE ReferenceElement_Pointer

!----------------------------------------------------------------------------
!                                ReferenceElementPointer@ConstructorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns a pointer to a copy of a reference element
!
! Allocates a new reference element of the same type as `refelem`.
! Then it copies the contents of `refelem` into it.
! If the type of `refelem` is not one of the specific reference
! elements, the function uses `refelem%name` to choose the type.
! If the name is not a known element type, the function returns a null
! pointer. A debug build also prints an error message.
!
! @note
! The caller owns the returned pointer and must free it.
! @endnote
!
! Examples
!
! - [test 1](|base|Geometry/examples/ReferenceElement_Pointer_test_1.F90)
! - [test 3](|base|Geometry/examples/ReferenceElement_Pointer_test_3.F90)
!
! See also: [[refelem_Constructor_1]]

INTERFACE ReferenceElement_Pointer
  MODULE FUNCTION refelem_Constructor_2(refelem) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element to copy
    CLASS(ReferenceElement_), POINTER :: ans
    !! pointer to the new copy, null if not supported
  END FUNCTION refelem_Constructor_2
END INTERFACE ReferenceElement_Pointer

!----------------------------------------------------------------------------
!                                         GetConnectivity@ConstrucorMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 16 June 2021
! summary: Returns the node numbers of the reference element
!
! Returns the node numbers of the cell topology of `obj`.
! The cell topology is the entry of `obj%topology` at position
! `SUM(obj%entityCounts)`.
!
! @note
! In debug builds, the function returns an empty vector when this
! topology is missing. Release builds do not check it.
! @endnote
!
! Returns:
!   ans : INTEGER(I4B) - node numbers of the element
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetConnectivity_test_1.F90)

INTERFACE GetConnectivity
  MODULE PURE FUNCTION refelem_Getnptrs(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B), ALLOCATABLE :: ans(:)
    !! node numbers of the element
  END FUNCTION refelem_Getnptrs
END INTERFACE GetConnectivity

!----------------------------------------------------------------------------
!                                            ElementType@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 21 May 2022
! summary: Returns the element type number from the element name
!
! Converts an element name, such as `"Triangle3"`, to its integer
! element type.
! The first two letters of the name choose the element family.
! The full name then chooses the member of that family.
!
! If the name is not known, the function returns 0.
!
! Returns:
!   ans : INTEGER(I4B) - element type, 0 for an unknown name
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementType_test_1.F90)
!
! See also: [[Element_Name]]

INTERFACE ElementType
  MODULE PURE FUNCTION Element_Type(Elemname) RESULT(ans)
    CHARACTER(*), INTENT(IN) :: Elemname
    !! element name, for example `"Triangle3"`
    INTEGER(I4B) :: ans
    !! element type, 0 for an unknown name
  END FUNCTION Element_Type
END INTERFACE ElementType

!----------------------------------------------------------------------------
!                                             ElementType@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2023-11-22
! summary: Returns the element type of a reference element
!
! Returns the integer element type stored in `obj`, for example
! `Triangle3`.
!
! Returns:
!   ans : INTEGER(I4B) - element type of `obj`
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementType_test_1.F90)
!
! See also: [[ElementName]]

INTERFACE ElementType
  MODULE PURE FUNCTION Element_Type_obj(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! element type of `obj`
  END FUNCTION Element_Type_obj
END INTERFACE ElementType

!----------------------------------------------------------------------------
!                                           ElementName@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns the element name from the element type
!
! Returns the name of an element as a string, for example `"Triangle3"`.
! It returns `"NONE"` if `elemType` is not a known element type.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - element name
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementName_test_1.F90)
!
! See also: [[ElementType]]

INTERFACE ElementName
  MODULE PURE FUNCTION Element_name(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle3`
    CHARACTER(:), ALLOCATABLE :: ans
    !! element name
  END FUNCTION Element_name
END INTERFACE ElementName

!----------------------------------------------------------------------------
!                                             ElementName@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns the element name of a reference element
!
! Returns the name of the element stored in `obj`, for example
! `"Triangle3"`.
! It returns `"NONE"` if the element type of `obj` is not known.
!
! Returns:
!   ans : CHARACTER(:), ALLOCATABLE - element name
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementName_test_1.F90)
!
! See also: [[Element_name]]

INTERFACE ElementName
  MODULE PURE FUNCTION Element_name_obj(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    CHARACTER(:), ALLOCATABLE :: ans
    !! element name
  END FUNCTION Element_name_obj
END INTERFACE ElementName

!----------------------------------------------------------------------------
!                                   TotalNodesInElement@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns the total number of nodes in an element
!
! Returns the number of nodes of the element type `elemType`.
! It returns 0 if `elemType` is not a known element type.
!
! Returns:
!   ans : INTEGER(I4B) - number of nodes
!
! Examples
!
! - [test 1](|base|Geometry/examples/TotalNodesInElement_test_1.F90)

INTERFACE TotalNodesInElement
  MODULE PURE FUNCTION Total_Nodes_In_Element(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle3`
    INTEGER(I4B) :: ans
    !! number of nodes, 0 for an unknown type
  END FUNCTION Total_Nodes_In_Element
END INTERFACE TotalNodesInElement

!----------------------------------------------------------------------------
!                                           ElementOrder@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns the order of an element from its element type
!
! Returns the polynomial order of the element type `elemType`.
! It returns 0 for a point and for an unknown element type.
!
! Returns:
!   ans : INTEGER(I4B) - element order
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementOrder_test_1.F90)
!
! See also: [[Element_Order_refelem]]

INTERFACE ElementOrder
  MODULE PURE FUNCTION Element_Order(elemType) RESULT(ans)
    INTEGER(I4B) :: ans
    !! element order, 0 for a point or an unknown type
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle6`
  END FUNCTION Element_Order
END INTERFACE ElementOrder

!----------------------------------------------------------------------------
!                                           ElementOrder@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns the order of a reference element
!
! Returns the element order stored in `refelem`.
!
! Returns:
!   ans : INTEGER(I4B) - element order
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementOrder_test_1.F90)
!
! See also: [[Element_Order]]

INTERFACE ElementOrder
  MODULE PURE FUNCTION Element_Order_refelem(refelem) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element
    INTEGER(I4B) :: ans
    !! element order of `refelem`
  END FUNCTION Element_Order_refelem
END INTERFACE ElementOrder

INTERFACE OPERATOR(.order.)
  MODULE PROCEDURE Element_Order_refelem, Element_Order
END INTERFACE OPERATOR(.order.)

!----------------------------------------------------------------------------
!                                            XiDimension@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-13
! summary: Returns the xi dimension of an element from its element type
!
! The xi dimension is the dimension of the reference element.
! It is 1 for a line and 2 for a triangle or quadrangle.
! It is 3 for a tetrahedron, hexahedron, prism or pyramid.
! It is 0 for a point and for an unknown element type.
!
! Returns:
!   ans : INTEGER(I4B) - xi dimension
!
! Examples
!
! - [test 1](|base|Geometry/examples/XiDimension_test_1.F90)
!
! See also: [[Elem_Xidimension2]]

INTERFACE XiDimension
  MODULE PURE FUNCTION Elem_XiDimension1(elemType) RESULT(ans)
    INTEGER(I4B) :: ans
    !! xi dimension, 0 for a point or an unknown type
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle3`
  END FUNCTION Elem_XiDimension1
END INTERFACE XiDimension

!----------------------------------------------------------------------------
!                                             Xidimension@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-13
! summary: Returns the xi dimension of a reference element
!
! Returns the xi dimension stored in `obj`.
! The xi dimension is the dimension of the reference element.
!
! Returns:
!   ans : INTEGER(I4B) - xi dimension
!
! Examples
!
! - [test 1](|base|Geometry/examples/XiDimension_test_1.F90)
!
! See also: [[Elem_XiDimension1]]

INTERFACE Xidimension
  MODULE PURE FUNCTION Elem_Xidimension2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! xi dimension of `obj`
  END FUNCTION Elem_Xidimension2
END INTERFACE Xidimension

!----------------------------------------------------------------------------
!                                                   isVolume@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if the element type is a volume element
!
! Volume elements are tetrahedra, hexahedra, prisms and pyramids of any
! order.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a volume element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsVolume_test_1.F90)
!
! See also: [[isVolume2]]

INTERFACE isVolume
  MODULE PURE FUNCTION isVolume1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron4`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a volume element
  END FUNCTION isVolume1
END INTERFACE isVolume

!----------------------------------------------------------------------------
!                                                   isVolume@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a volume element
!
! Checks the element type stored in `obj`.
! See [[isVolume1]] for the list of volume elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a volume element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsVolume_test_1.F90)

INTERFACE isVolume
  MODULE PURE FUNCTION isVolume2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a volume element
  END FUNCTION isVolume2
END INTERFACE isVolume

!----------------------------------------------------------------------------
!                                                 isSurface@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if the element type is a surface element
!
! Surface elements are triangles and quadrangles of any order.
!
! Changes:
!   - 2026-12-11: All triangle and quadrangle types give `.TRUE.`
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a surface element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsSurface_test_1.F90)
! - [test 2](|base|Geometry/examples/IsSurface_test_2.F90)
!
! See also: [[isSurface2]]

INTERFACE isSurface
  MODULE PURE FUNCTION isSurface1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle3`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a surface element
  END FUNCTION isSurface1
END INTERFACE isSurface

!----------------------------------------------------------------------------
!                                                 isSurface@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a surface element
!
! Checks the element type stored in `obj`.
! See [[isSurface1]] for the list of surface elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a surface element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsSurface_test_1.F90)

INTERFACE isSurface
  MODULE PURE FUNCTION isSurface2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a surface element
  END FUNCTION isSurface2
END INTERFACE isSurface

!----------------------------------------------------------------------------
!                                                    isLine@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if the element type is a line element
!
! Line elements are `Line2` to `Line11`.
!
! Changes:
!   - 2026-12-11: `Line7` to `Line11` give `.TRUE.`
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a line element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsLine_test_1.F90)
! - [test 2](|base|Geometry/examples/IsLine_test_2.F90)
!
! See also: [[isLine2]]

INTERFACE isLine
  MODULE PURE FUNCTION isLine1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Line2`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a line element
  END FUNCTION isLine1
END INTERFACE isLine

!----------------------------------------------------------------------------
!                                                    isLine@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a line element
!
! Checks the element type stored in `obj`.
! See [[isLine1]] for the list of line elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a line element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsLine_test_1.F90)

INTERFACE isLine
  MODULE PURE FUNCTION isLine2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a line element
  END FUNCTION isLine2
END INTERFACE isLine

!----------------------------------------------------------------------------
!                                                   isPoint@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if the element type is a point element
!
! The only point element is `Point1`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a point element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsPoint_test_1.F90)
!
! See also: [[isPoint2]]

INTERFACE isPoint
  MODULE PURE FUNCTION isPoint1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Point1`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is `Point1`
  END FUNCTION isPoint1
END INTERFACE isPoint

!----------------------------------------------------------------------------
!                                                   isPoint@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a point element
!
! Checks the element type stored in `obj`.
! The only point element is `Point1`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a point element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsPoint_test_1.F90)

INTERFACE isPoint
  MODULE PURE FUNCTION isPoint2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a point element
  END FUNCTION isPoint2
END INTERFACE isPoint

!----------------------------------------------------------------------------
!                                                 isTriangle@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if the element type is a triangle element
!
! Triangle elements are all types whose [[ElementTopology]] is a
! triangle, from `Triangle3` to `Triangle66`.
!
! Changes:
!   - 2026-12-11: All triangle types give `.TRUE.`
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a triangle element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsTriangle_test_1.F90)
! - [test 2](|base|Geometry/examples/IsTriangle_test_2.F90)
!
! See also: [[isTriangle2]]

INTERFACE isTriangle
  MODULE PURE FUNCTION isTriangle1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle3`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a triangle element
  END FUNCTION isTriangle1
END INTERFACE isTriangle

!----------------------------------------------------------------------------
!                                                 isTriangle@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a triangle element
!
! Checks the element type stored in `obj`.
! See [[isTriangle1]] for the list of triangle elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a triangle element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsTriangle_test_1.F90)

INTERFACE isTriangle
  MODULE PURE FUNCTION isTriangle2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a triangle element
  END FUNCTION isTriangle2
END INTERFACE isTriangle

!----------------------------------------------------------------------------
!                                               isQuadrangle@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if the element type is a quadrangle element
!
! Quadrangle elements are all types whose [[ElementTopology]] is a
! quadrangle, from `Quadrangle4` to `Quadrangle121`.
!
! Changes:
!   - 2026-12-11: All quadrangle types give `.TRUE.`
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a quadrangle element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsQuadrangle_test_1.F90)
! - [test 2](|base|Geometry/examples/IsQuadrangle_test_2.F90)
!
! See also: [[isQuadrangle2]]

INTERFACE isQuadrangle
  MODULE PURE FUNCTION isQuadrangle1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Quadrangle4`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a quadrangle element
  END FUNCTION isQuadrangle1
END INTERFACE isQuadrangle

!----------------------------------------------------------------------------
!                                               isQuadrangle@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a quadrangle element
!
! Checks the element type stored in `obj`.
! See [[isQuadrangle1]] for the list of quadrangle elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a quadrangle element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsQuadrangle_test_1.F90)

INTERFACE isQuadrangle
  MODULE PURE FUNCTION isQuadrangle2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a quadrangle element
  END FUNCTION isQuadrangle2
END INTERFACE isQuadrangle

!----------------------------------------------------------------------------
!                                             isTetrahedron@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if an element type is a tetrahedron element
!
! Checks the element type `elemType`.
! The tetrahedron elements are `Tetrahedron4`, `Tetrahedron10`,
! `Tetrahedron20`, `Tetrahedron35` and `Tetrahedron56`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a tetrahedron element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsTetrahedron_test_1.F90)

INTERFACE isTetrahedron
  MODULE PURE FUNCTION isTetrahedron1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Tetrahedron4`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a tetrahedron element
  END FUNCTION isTetrahedron1
END INTERFACE isTetrahedron

!----------------------------------------------------------------------------
!                                             isTetrahedron@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a tetrahedron element
!
! Checks the element type stored in `obj`.
! See [[isTetrahedron1]] for the list of tetrahedron elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a tetrahedron element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsTetrahedron_test_1.F90)

INTERFACE isTetrahedron
  MODULE PURE FUNCTION isTetrahedron2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a tetrahedron element
  END FUNCTION isTetrahedron2
END INTERFACE isTetrahedron

!----------------------------------------------------------------------------
!                                             isHexahedron@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if an element type is a hexahedron element
!
! Checks the element type `elemType`.
! The hexahedron elements are `Hexahedron8`, `Hexahedron20`,
! `Hexahedron27`, `Hexahedron64` and `Hexahedron125`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a hexahedron element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsHexahedron_test_1.F90)

INTERFACE isHexahedron
  MODULE PURE FUNCTION isHexahedron1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Hexahedron8`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a hexahedron element
  END FUNCTION isHexahedron1
END INTERFACE isHexahedron

!----------------------------------------------------------------------------
!                                             isHexahedron@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a hexahedron element
!
! Checks the element type stored in `obj`.
! See [[isHexahedron1]] for the list of hexahedron elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a hexahedron element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsHexahedron_test_1.F90)

INTERFACE isHexahedron
  MODULE PURE FUNCTION isHexahedron2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a hexahedron element
  END FUNCTION isHexahedron2
END INTERFACE isHexahedron

!----------------------------------------------------------------------------
!                                                    isPrism@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if an element type is a prism element
!
! Checks the element type `elemType`.
! The prism elements are `Prism6`, `Prism15` and `Prism18`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a prism element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsPrism_test_1.F90)

INTERFACE isPrism
  MODULE PURE FUNCTION isPrism1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Prism6`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a prism element
  END FUNCTION isPrism1
END INTERFACE isPrism

!----------------------------------------------------------------------------
!                                                    isPrism@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a prism element
!
! Checks the element type stored in `obj`.
! See [[isPrism1]] for the list of prism elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a prism element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsPrism_test_1.F90)

INTERFACE isPrism
  MODULE PURE FUNCTION isPrism2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a prism element
  END FUNCTION isPrism2
END INTERFACE isPrism

!----------------------------------------------------------------------------
!                                                 isPyramid@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if an element type is a pyramid element
!
! Checks the element type `elemType`.
! The pyramid elements are `Pyramid5`, `Pyramid13` and `Pyramid14`.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a pyramid element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsPyramid_test_1.F90)

INTERFACE isPyramid
  MODULE PURE FUNCTION isPyramid1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Pyramid5`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a pyramid element
  END FUNCTION isPyramid1
END INTERFACE isPyramid

!----------------------------------------------------------------------------
!                                                 isPyramid@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a pyramid element
!
! Checks the element type stored in `obj`.
! See [[isPyramid1]] for the list of pyramid elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a pyramid element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsPyramid_test_1.F90)

INTERFACE isPyramid
  MODULE PURE FUNCTION isPyramid2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a pyramid element
  END FUNCTION isPyramid2
END INTERFACE isPyramid

!----------------------------------------------------------------------------
!                                       isSerendipityElement@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if an element type is a serendipity element
!
! Checks the element type `elemType`.
! The serendipity elements are `Triangle9`, `Triangle12`,
! `Triangle15b`, `Quadrangle8`, `Hexahedron20`, `Prism15` and
! `Pyramid13`.
!
! Changes:
!   - 2026-12-11: The 3D serendipity elements are in the list
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a serendipity element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsSerendipityElement_test_1.F90)
! - [test 2](|base|Geometry/examples/IsSerendipityElement_test_2.F90)

INTERFACE isSerendipityElement
  MODULE PURE FUNCTION isSerendipityElement1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Quadrangle8`
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `elemType` is a serendipity element
  END FUNCTION isSerendipityElement1
END INTERFACE isSerendipityElement

!----------------------------------------------------------------------------
!                                       isSerendipityElement@EnquireMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-05-21
! summary: Returns true if a reference element is a serendipity element
!
! Checks the element type stored in `obj`.
! See [[isSerendipityElement1]] for the list of serendipity elements.
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` for a serendipity element
!
! Examples
!
! - [test 1](|base|Geometry/examples/IsSerendipityElement_test_1.F90)

INTERFACE isSerendipityElement
  MODULE PURE FUNCTION isSerendipityElement2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if `obj` is a serendipity element
  END FUNCTION isSerendipityElement2
END INTERFACE isSerendipityElement

!----------------------------------------------------------------------------
!                                         ElementTopology@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns the topology of an element type
!
! This function returns the basic shape of the element type `elemType`.
! For example, `Triangle6` gives the triangle topology.
!
! The result is a member of `TypeElemNameOpt`: point, line, triangle,
! quadrangle, tetrahedron, hexahedron, prism or pyramid.
! It returns 0 if `elemType` is not known.
!
! The operator `.topology.` does the same.
!
! Returns:
!   ans : INTEGER(I4B) - element topology
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementTopology_test_1.F90)
!
! See also: [[refelem_ElementTopology2]]

INTERFACE ElementTopology
  MODULE PURE FUNCTION refelem_ElementTopology1(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B) :: ans
    !! element topology
  END FUNCTION refelem_ElementTopology1
END INTERFACE ElementTopology

INTERFACE OPERATOR(.topology.)
  MODULE PROCEDURE refelem_ElementTopology1
END INTERFACE OPERATOR(.topology.)

!----------------------------------------------------------------------------
!                                       ElementTopology@ElementNameMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-11-10
! summary: Returns the topology of a reference element
!
! This function returns the basic shape of the reference element `obj`.
! It uses the element type `obj%name`.
!
! It returns 0 if the element type is not known.
!
! The operator `.topology.` does the same.
!
! Returns:
!   ans : INTEGER(I4B) - element topology
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementTopology_test_1.F90)
!
! See also: [[refelem_ElementTopology1]]

INTERFACE ElementTopology
  MODULE PURE FUNCTION refelem_ElementTopology2(obj) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: obj
    !! reference element
    INTEGER(I4B) :: ans
    !! element topology
  END FUNCTION refelem_ElementTopology2
END INTERFACE ElementTopology

INTERFACE OPERATOR(.topology.)
  MODULE PROCEDURE refelem_ElementTopology2
END INTERFACE OPERATOR(.topology.)

!----------------------------------------------------------------------------
!                                            FacetMatrix@FacetElementMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-11
! summary: Returns the facet matrix of a reference element
!
! This function returns one row per facet of `refelem`.
! The columns of each row are:
!
! 1. element type of the facet
! 2. xi dimension of the facet
! 3. number of nodes `nns` of the facet
! 4. local node numbers of the facet, in columns 4 to `nns + 3`
!
! The matrix has `3 + MAX(nns)` columns.
! Unused entries are 0.
!
! If the xi dimension of `refelem` is 0, the matrix has 0 rows and 3
! columns. This is so for a point and for an empty reference element.
!
! Changes:
!   - 2026-12-11: A point gives a matrix with 0 rows
!
! Returns:
!   FM : INTEGER(I4B) - facet matrix, one row per facet
!
! Examples
!
! - [test 1](|base|Geometry/examples/FacetMatrix_test_1.F90)
! - [test 2](|base|Geometry/examples/FacetMatrix_test_2.F90)

INTERFACE FacetMatrix
  MODULE PURE FUNCTION Facet_Matrix_refelem(refelem) RESULT(FM)
    INTEGER(I4B), ALLOCATABLE :: FM(:, :)
    !! facet matrix, one row per facet
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element
  END FUNCTION Facet_Matrix_refelem
END INTERFACE FacetMatrix

!----------------------------------------------------------------------------
!                                          FacetElements@FacetElementMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-25
! summary: Returns the facet elements of a reference element
!
! This routine fills `ans` with one reference element per facet of
! `refelem`.
!
! `SIZE(ans)` must equal the number of facets.
! If the topology of `refelem` is not supported, `ans` is not changed.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetFacetElements_test_1.F90)
!
! See also: [[refelem_GetFacetElements2]]

INTERFACE GetFacetElements
  MODULE SUBROUTINE refelem_GetFacetElements1(refelem, ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! facet elements, `SIZE(ans)` is the number of facets
  END SUBROUTINE refelem_GetFacetElements1
END INTERFACE GetFacetElements

!----------------------------------------------------------------------------
!                                          FacetElements@FacetElementMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2024-03-25
! summary: Returns the facet elements of an element type
!
! This routine fills `ans` with one reference element per facet.
! The element has the type `elemType` and the spatial dimension `nsd`.
!
! `SIZE(ans)` must equal the number of facets.
! If `elemType` is not a supported element, `ans` is not changed.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetFacetElements_test_1.F90)
!
! See also: [[refelem_GetFacetElements1]]

INTERFACE GetFacetElements
  MODULE SUBROUTINE refelem_GetFacetElements2(elemType, nsd, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(IN) :: nsd
    !! spatial dimension
    TYPE(ReferenceElement_), INTENT(INOUT) :: ans(:)
    !! facet elements, `SIZE(ans)` is the number of facets
  END SUBROUTINE refelem_GetFacetElements2
END INTERFACE GetFacetElements

!----------------------------------------------------------------------------
!                                       FaceToCellCoord_@FacetElementMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: Maps points on the reference face to a face of the cell
!
! Maps points on the reference face to the face `localFaceNumber` of a
! cell. Column `q` of `ans` is the image of column `q` of `eta`.
!
! `xij` holds the vertex coordinates of the cell, one column per vertex.
! Pass the vertices of the reference cell to get reference coordinates.
! The routine does not depend on the domain (unit or biunit) of the cell.
!
! The face vertices $\mathbf{x}_1, \ldots$ follow the local face
! numbering of the cell, given by `FacetConnectivity_Triangle`,
! `FacetConnectivity_Quadrangle`, `FacetConnectivity_Tetrahedron` and
! `FacetConnectivity_Hexahedron`. The face quadrature of `QuadratureOpt_`
! in classes uses the same numbering.
!
! The map depends on the cell:
!
! 1. Line: the face is a vertex. Every column of `ans` is the vertex
!    `localFaceNumber`, and the routine does not read `eta`.
! 2. Triangle and quadrangle: the face is a line, and the map is linear.
! 3. Tetrahedron: the face is a triangle, and the map is affine. The
!    routine finds the barycentric coordinates $\lambda_k$ of each point.
! 4. Hexahedron: the face is a quadrangle, and the map is bilinear.
!
! @note
! The domain of `eta` depends on the face:
!
! - line face: `eta(1, :)` lies on the biunit line [-1, 1];
! - triangle face: `eta(1:2, :)` lies on the reference triangle given by
!   `refTriangle`, unit or biunit;
! - quadrangle face: `eta(1:2, :)` lies on the biunit square [-1, 1]^2.
!
! The routine does not convert unit lines or unit squares.
! @endnote
!
! @note
! The routine does not support prisms and pyramids.
! For these and other cells it does not change `ans`, and sets `nrow`
! and `ncol` to zero.
! @endnote
!
! Formula:
!   $$ \mathbf{x}_q = \frac{1 - \eta_q}{2} \mathbf{x}_1
!   + \frac{1 + \eta_q}{2} \mathbf{x}_2 \quad \text{(line face)} $$
!   $$ \mathbf{x}_q = \sum_{k=1}^{3} \lambda_k(\hat{\eta}_q)
!   \mathbf{x}_k \quad \text{(triangle face)} $$
!
! Examples
!
! - [test 1](|base|Geometry/examples/FaceToCellCoord__test_1.F90)
!   triangle and quadrangle cells
! - [test 2](|base|Geometry/examples/FaceToCellCoord__test_2.F90)
!   line, tetrahedron and hexahedron cells
!
! See also: [[obj_InitiateFacetQuadrature4]]

INTERFACE
  MODULE SUBROUTINE FaceToCellCoord_(elemTopo, localFaceNumber, xij, eta, &
                                     ans, nrow, ncol, refTriangle)
    INTEGER(I4B), INTENT(IN) :: elemTopo
    !! topology of the cell, for example `Triangle` or `Hexahedron`.
    !! Use `ElementTopology(elemType)` to get it from an element type.
    INTEGER(I4B), INTENT(IN) :: localFaceNumber
    !! local face number in the cell, starting from 1
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates of the cell, `xij(1:nsd, 1:nnv)`
    REAL(DFP), INTENT(IN) :: eta(:, :)
    !! points on the reference face, `eta(1:xidim - 1, 1:np)`.
    !! The routine reads only the coordinate rows, so `eta` may hold
    !! quadrature points with the weights in its last row.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points on the face of the cell, `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written, `SIZE(xij, 1)`
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, `SIZE(eta, 2)`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refTriangle
    !! reference triangle of the faces of a tetrahedron, `"UNIT"` or
    !! `"BIUNIT"`; default `"UNIT"`. Other cells do not use it.
  END SUBROUTINE FaceToCellCoord_
END INTERFACE

!----------------------------------------------------------------------------
!                                  FaceLocalToCanonical_@FacetElementMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: Maps points on a face from the local to the canonical order
!
! Takes points on the reference face, given in the local vertex order of
! a cell. Returns the same points in the canonical order of the face.
! Column `q` of `ans` is the image of column `q` of `eta`.
!
! The canonical order starts at the smallest global vertex number.
! It is the same in every cell that shares the face, so two cells can
! compare points on the face in this order.
!
! `faceOrient` is the orientation code that the mesh stores for the face.
! [[FaceShapeMetaData_Triangle]] and [[FaceShapeMetaData_Quadrangle]]
! compute it. A line face has a sign $o_1$: it is 1 if the first global
! vertex number of the face is smaller than the second.
!
! The map depends on the face:
!
! 1. Line, `faceOrient(1) = o_1`: $s = o_1 \xi$.
! 2. Quadrangle, `faceOrient(1:3) = (o_1, o_2, o_3)`: if $o_3 = 1$,
!    $s_1 = o_1 \xi_1$ and $s_2 = o_2 \xi_2$. If $o_3 = -1$,
!    $s_1 = o_2 \xi_2$ and $s_2 = o_1 \xi_1$.
! 3. Triangle, `faceOrient(1:2) = (r, o)`: canonical vertex $k$ is local
!    vertex $p(k)$, with $p = (a_1, a_2, a_3)$ if $o = 1$ and
!    $p = (a_1, a_3, a_2)$ if $o = -1$. Here $a_1 = r + 1$ and $a_2$,
!    $a_3$ follow $a_1$ cyclically. The routine permutes the barycentric
!    coordinates: $\mu_k = \lambda_{p(k)}$.
!
! @note
! Line and quadrangle faces are biunit. A triangle face is the unit or
! biunit triangle, as `refTriangle` says.
! @endnote
!
! @note
! For other face topologies the routine does not change `ans`, and sets
! `nrow` and `ncol` to zero.
! @endnote
!
! Examples
!
! - [test 1](|base|Geometry/examples/FaceLocalToCanonical__test_1.F90)
!   line, quadrangle and triangle faces, with the inverse
!
! See also: [[FaceCanonicalToLocal_]], [[FaceToCellCoord_]]

INTERFACE
  MODULE SUBROUTINE FaceLocalToCanonical_(faceTopo, faceOrient, eta, ans, &
                                          nrow, ncol, refTriangle)
    INTEGER(I4B), INTENT(IN) :: faceTopo
    !! topology of the face: `Line`, `Triangle` or `Quadrangle`
    INTEGER(I4B), INTENT(IN) :: faceOrient(:)
    !! orientation code of the face in the cell. Size at least 1 for a
    !! line, 2 for a triangle and 3 for a quadrangle.
    REAL(DFP), INTENT(IN) :: eta(:, :)
    !! points on the reference face in the local order,
    !! `eta(1:xidim, 1:np)`. The routine ignores extra rows, such as
    !! the weights of quadrature points.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the canonical order, `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written: 1 for a line, 2 for other faces
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, `SIZE(eta, 2)`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refTriangle
    !! reference triangle of a triangle face, `"UNIT"` or `"BIUNIT"`;
    !! default `"UNIT"`. Other faces do not use it.
  END SUBROUTINE FaceLocalToCanonical_
END INTERFACE

!----------------------------------------------------------------------------
!                                  FaceCanonicalToLocal_@FacetElementMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-12-27
! summary: Maps points on a face from the canonical to the local order
!
! The inverse of [[FaceLocalToCanonical_]]. Takes points on the reference
! face in the canonical order, and returns them in the local vertex
! order of the cell whose orientation code is `faceOrient`.
!
! The map depends on the face:
!
! 1. Line: $\xi = o_1 s$.
! 2. Quadrangle: if $o_3 = 1$, $\xi_1 = o_1 s_1$ and $\xi_2 = o_2 s_2$.
!    If $o_3 = -1$, $\xi_1 = o_1 s_2$ and $\xi_2 = o_2 s_1$.
! 3. Triangle: $\lambda_{p(k)} = \mu_k$, with $p$ as in
!    [[FaceLocalToCanonical_]].
!
! To map points on a shared face from the master cell to the slave cell,
! call [[FaceLocalToCanonical_]] with the code of the master, then this
! routine with the code of the slave.
!
! @note
! Line and quadrangle faces are biunit. A triangle face is the unit or
! biunit triangle, as `refTriangle` says.
! For other face topologies the routine does not change `ans`, and sets
! `nrow` and `ncol` to zero.
! @endnote
!
! Examples
!
! - [test 1](|base|Geometry/examples/FaceLocalToCanonical__test_1.F90)
!   line, quadrangle and triangle faces, with the inverse
!
! See also: [[FaceLocalToCanonical_]], [[FaceToCellCoord_]]

INTERFACE
  MODULE SUBROUTINE FaceCanonicalToLocal_(faceTopo, faceOrient, eta, ans, &
                                          nrow, ncol, refTriangle)
    INTEGER(I4B), INTENT(IN) :: faceTopo
    !! topology of the face: `Line`, `Triangle` or `Quadrangle`
    INTEGER(I4B), INTENT(IN) :: faceOrient(:)
    !! orientation code of the face in the cell. Size at least 1 for a
    !! line, 2 for a triangle and 3 for a quadrangle.
    REAL(DFP), INTENT(IN) :: eta(:, :)
    !! points on the reference face in the canonical order,
    !! `eta(1:xidim, 1:np)`. The routine ignores extra rows.
    REAL(DFP), INTENT(INOUT) :: ans(:, :)
    !! points in the local order, `ans(1:nrow, 1:ncol)`
    INTEGER(I4B), INTENT(OUT) :: nrow
    !! number of rows written: 1 for a line, 2 for other faces
    INTEGER(I4B), INTENT(OUT) :: ncol
    !! number of columns written, `SIZE(eta, 2)`
    CHARACTER(*), OPTIONAL, INTENT(IN) :: refTriangle
    !! reference triangle of a triangle face, `"UNIT"` or `"BIUNIT"`;
    !! default `"UNIT"`. Other faces do not use it.
  END SUBROUTINE FaceCanonicalToLocal_
END INTERFACE

!----------------------------------------------------------------------------
!                                             FacetTopology@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-16
! summary: Returns the facet topology of the given element type
!
! This routine fills `ans` with the topology of each facet of an
! element of type `elemType`.
! Each facet gets the node numbers of its own nodes, taken from `nptrs`.
!
! `SIZE(ans)` must equal the number of facets of the element.
! If `elemType` is not a supported element, `ans` is not changed.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetFacetTopology_test_1.F90)

INTERFACE GetFacetTopology
  MODULE PURE SUBROUTINE refelem_GetFacetTopology(elemType, nptrs, ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type
    INTEGER(I4B), INTENT(IN) :: nptrs(:)
    !! node numbers of the element
    TYPE(ReferenceTopology_), INTENT(INOUT) :: ans(:)
    !! topology of each facet, `SIZE(ans)` is the number of facets
  END SUBROUTINE refelem_GetFacetTopology
END INTERFACE GetFacetTopology

!----------------------------------------------------------------------------
!                                     LocalNodeCoord@LocalNodeCoordsMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-11
! summary: Returns the local node coordinates of a reference element
!
! This function returns a copy of `refelem%xij`, one node per column.
!
! If `refelem%xij` is not allocated, the result has shape `(0, 0)`.
!
! Returns:
!   nodecoord : REAL(DFP) - node coordinates, one node per column
!
! Examples
!
! - [test 1](|base|Geometry/examples/LocalNodeCoord_test_1.F90)

INTERFACE LocalNodeCoord
  MODULE PURE FUNCTION Local_NodeCoord_refelem(refelem) RESULT(nodecoord)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element
    REAL(DFP), ALLOCATABLE :: nodecoord(:, :)
    !! node coordinates, one node per column
  END FUNCTION Local_NodeCoord_refelem
END INTERFACE LocalNodeCoord

!----------------------------------------------------------------------------
!                                         MeasureSimplex@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-11
! summary: Returns the length, area or volume of an element
!
! This function returns the measure of the element with vertex
! coordinates `XiJ`.
! The measure is a length for a line.
! It is an area for a 2D element.
! It is a volume for a 3D element.
! The type of `refelem` selects the formula.
!
! It returns 0 if `refelem` is not one of the supported element shapes.
!
! Returns:
!   ans : REAL(DFP) - length, area or volume
!
! Examples
!
! - [test 1](|base|Geometry/examples/MeasureSimplex_test_1.F90)
!
! See also: [[ElementQuality]]

INTERFACE MeasureSimplex
  MODULE PURE FUNCTION Measure_Simplex(refelem, XiJ) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element, its type selects the formula
    REAL(DFP), INTENT(IN) :: XiJ(:, :)
    !! vertex coordinates, one vertex per column
    REAL(DFP) :: ans
    !! length, area or volume
  END FUNCTION Measure_Simplex
END INTERFACE MeasureSimplex

!----------------------------------------------------------------------------
!                                            ElementQuality@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-11
! summary: Returns a quality measure of an element
!
! This function returns the quality measure `measure` of the element
! with vertex coordinates `xij`.
! The type of `refelem` selects the formula.
! If `refelem` is a plain `ReferenceElement_`, its `name` selects the
! formula.
!
! Use a member of `QualityMeasure`, for example `area`, `edgeRatio`
! or `radiusRatio`.
!
! It returns 0 if `refelem` is not one of the supported element shapes.
!
! Returns:
!   ans : REAL(DFP) - value of the quality measure
!
! Examples
!
! - [test 1](|base|Geometry/examples/ElementQuality_test_1.F90)
! - [test 2](|base|Geometry/examples/ElementQuality_test_2.F90)
!
! See also: [[MeasureSimplex]]

INTERFACE ElementQuality
  MODULE FUNCTION Element_Quality(refelem, xij, measure) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element, its type selects the formula
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! vertex coordinates, one vertex per column
    INTEGER(I4B), INTENT(IN) :: measure
    !! quality measure, a member of `QualityMeasure`
    REAL(DFP) :: ans
    !! value of the quality measure
  END FUNCTION Element_Quality
END INTERFACE ElementQuality

!----------------------------------------------------------------------------
!                                             ContainsPoint@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2022-04-11
! summary: Returns true if the given point is inside the element
!
! Returns `.TRUE.` if the point `x` lies in the element `refelem`.
! `xij` holds the vertex coordinates of the element. The edges are
! straight, also for a high-order element. A point on the boundary is
! inside.
!
! The routine calls the function of the element:
!
! | Type of `refelem`       | Function                         |
! | ----------------------- | -------------------------------- |
! | `ReferenceLine_`        | [[Contains_Point_Line]]          |
! | `ReferenceTriangle_`    | [[Triangle_Contains_Point]]      |
! | `ReferenceQuadrangle_`  | [[Contains_Point_Quadrangle]]    |
! | `ReferenceTetrahedron_` | [[Contains_Point_Tetrahedron]]   |
! | `ReferenceHexahedron_`  | [[Contains_Point_Hexahedron]]    |
! | `ReferencePrism_`       | [[Contains_Point_Prism]]         |
! | `ReferencePyramid_`     | [[Contains_Point_Pyramid]]       |
!
! For a `ReferenceElement_`, such as a high-order element, the routine
! finds the shape from `refelem%name`.
!
! @warning
! For any other element, such as a point, the result is `.FALSE.`. A debug
! build also prints an error message.
! @endwarning
!
! Changes:
!   - 2026-12-11: The routine no longer stops the program
!   - 2026-12-25: Added line, quadrangle and tetrahedron
!   - 2026-12-25: Added elements of type `ReferenceElement_`
!   - 2026-12-25: Added hexahedron, prism and pyramid
!
! Returns:
!   ans : LOGICAL(LGT) - `.TRUE.` if `x` is inside the element
!
! Examples
!
! - [test 1](|base|Geometry/examples/ContainsPoint_test_1.F90)
! - [test 2](|base|Geometry/examples/ContainsPoint_test_2.F90)
!   with elements in 3D
! - [test 3](|base|Geometry/examples/ContainsPoint_test_3.F90)
!   with a line, a quadrangle and a tetrahedron
! - [test 4](|base|Geometry/examples/ContainsPoint_test_4.F90)
!   with high-order elements
! - [test 5](|base|Geometry/examples/ContainsPoint_test_5.F90)
!   with a hexahedron, a prism and a pyramid

INTERFACE ContainsPoint
  MODULE FUNCTION contains_point(refelem, xij, x) RESULT(ans)
    CLASS(ReferenceElement_), INTENT(IN) :: refelem
    !! reference element of any shape except a point
    REAL(DFP), INTENT(IN) :: xij(:, :)
    !! node coordinates, one node per column, vertices first
    REAL(DFP), INTENT(IN) :: x(:)
    !! coordinates of the query point
    LOGICAL(LGT) :: ans
    !! `.TRUE.` if the point is inside the element
  END FUNCTION contains_point
END INTERFACE ContainsPoint

!----------------------------------------------------------------------------
!                                             TotalEntities@GeometryMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2021-06-16
! summary: Total entities present in an element
!
! Returns the number of nodes, edges, faces and cells of an element.
! The result is an array of size 4, in this order.
! For a 2D element, the number of faces is 1 and the number of cells is 0.
! A point has 1 node and nothing else.
! If `elemType` is not a known element type, all four values are 0.
!
! Changes:
!   - 2026-12-11: A point has no edges
!
! Returns:
!   ans : INTEGER(I4B) - `[nodes, edges, faces, cells]`
!
! Examples
!
! - [test 1](|base|Geometry/examples/TotalEntities_test_1.F90)
! - [test 2](|base|Geometry/examples/TotalEntities_test_2.F90)

INTERFACE TotalEntities
  MODULE PURE FUNCTION refelem_TotalEntities(elemType) RESULT(ans)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Triangle6`
    INTEGER(I4B) :: ans(4)
    !! number of nodes, edges, faces and cells
  END FUNCTION refelem_TotalEntities
END INTERFACE TotalEntities

!----------------------------------------------------------------------------
!                                              getVTKelementType@VTKMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Returns the VTK cell type and node order of an element
!
! Returns the VTK cell type of the element `elemType`.
! It also returns `nptrs`, the node order that maps the element nodes to
! the VTK nodes.
!
! On return, the size of `nptrs` is the number of nodes of the element.
! The routine allocates `nptrs` again if its size is different.
!
! If `elemType` is not supported, `vtk_type` is -1 and the values in
! `nptrs` are not set.
!
! Changes:
!   - 2026-12-11: An allocated `nptrs` of another size is resized
!
! Examples
!
! - [test 2](|base|Geometry/examples/GetVTKElementType_test_2.F90)
! - [test 6](|base|Geometry/examples/GetVTKElementType_test_6.F90)
!
! See also: [[GetVTKElementType1_]]

INTERFACE GetVTKElementType
  MODULE PURE SUBROUTINE GetVTKElementType1(elemType, vtk_type, nptrs)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Quadrangle4`
    INTEGER(INT8), INTENT(OUT) :: vtk_type
    !! VTK cell type, -1 if `elemType` is not supported
    INTEGER(I4B), ALLOCATABLE, INTENT(INOUT) :: nptrs(:)
    !! node order, `nptrs(i)` is the element node at VTK node `i`
  END SUBROUTINE GetVTKElementType1
END INTERFACE GetVTKElementType

!----------------------------------------------------------------------------
!                                               GetVTKElementType@VTKMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Returns the VTK cell type and node order without allocation
!
! Returns the VTK cell type of the element `elemType`.
! It also writes the node order into `nptrs` and returns its used size
! in `tsize`.
!
! This routine does not allocate. `nptrs` must be large enough for the
! element.
!
! If `elemType` is not supported, `vtk_type` is -1 and `tsize` is 0.
! `Pyramid14` is not supported, because VTK has no 14-node pyramid.
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetVTKElementType_test_1.F90)
! - [test 2](|base|Geometry/examples/GetVTKElementType_test_2.F90)
! - [test 4](|base|Geometry/examples/GetVTKElementType_test_4.F90)
!
! See also: [[GetVTKElementType1]]

INTERFACE GetVTKElementType_
  MODULE PURE SUBROUTINE GetVTKElementType1_(elemType, vtk_type, nptrs, tsize)
    INTEGER(I4B), INTENT(IN) :: elemType
    !! element type, for example `Quadrangle4`
    INTEGER(INT8), INTENT(OUT) :: vtk_type
    !! VTK cell type, -1 if `elemType` is not supported
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! node order, `nptrs(i)` is the element node at VTK node `i`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `nptrs`
  END SUBROUTINE GetVTKElementType1_
END INTERFACE GetVTKElementType_

!----------------------------------------------------------------------------
!                                               GetVTKElementType@VTKMethods
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Returns the VTK cell type and node order from a topology
!
! Returns the VTK cell type for a topology and an order.
! It also writes the node order into `nptrs` and returns its used size
! in `tsize`.
!
! This routine does not allocate. `nptrs` must be large enough for the
! element.
!
! A pyramid of order 2 gives the 13-node VTK pyramid, because VTK has no
! 14-node pyramid.
!
! If the topology or the order is not supported, `vtk_type` is -1 and
! `tsize` is 0.
!
! Changes:
!   - 2026-12-11: A pyramid of order 2 is supported
!
! Examples
!
! - [test 1](|base|Geometry/examples/GetVTKElementType_test_1.F90)
! - [test 3](|base|Geometry/examples/GetVTKElementType_test_3.F90)
! - [test 5](|base|Geometry/examples/GetVTKElementType_test_5.F90)
!
! See also: [[GetVTKElementType1_]]

INTERFACE
  MODULE PURE SUBROUTINE GetVTKElementTypeFromTopology_(topoType, order, &
                                                        vtk_type, nptrs, &
                                                        tsize)
    INTEGER(I4B), INTENT(IN) :: topoType
    !! topology, a member of `TypeElemNameOpt`, for example
    !! `TypeElemNameOpt%triangle`
    INTEGER(I4B), INTENT(IN) :: order
    !! order of the element
    INTEGER(INT8), INTENT(OUT) :: vtk_type
    !! VTK cell type, -1 if not supported
    INTEGER(I4B), INTENT(INOUT) :: nptrs(:)
    !! node order, `nptrs(i)` is the element node at VTK node `i`
    INTEGER(I4B), INTENT(OUT) :: tsize
    !! number of entries written in `nptrs`
  END SUBROUTINE GetVTKElementTypeFromTopology_
END INTERFACE

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END MODULE ReferenceElement_Method
