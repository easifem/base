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
! date: 2 March 2021
! summary: This submodule defines methods for [[ReferencePrism_]]

SUBMODULE(ReferencePrism_Method) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE ArangeUtility, ONLY: arange
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: LGT
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point
USE GlobalData, ONLY: Prism
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: stderr
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: FacetMatrix
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceElement_Method, ONLY: RefTopoReallocate
USE ReferenceQuadrangle_Method, ONLY: ElementOrder_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: FacetTopology_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: TotalEntities_Quadrangle
USE ReferenceTriangle_Method, ONLY: ElementOrder_Triangle
USE ReferenceTriangle_Method, ONLY: FacetTopology_Triangle
USE ReferenceTriangle_Method, ONLY: TotalEntities_Triangle
USE StringUtility, ONLY: UpperCase
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                        ElementName_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Prism
SELECT CASE (elemType)
CASE (Prism6)
  ans = "Prism6"

CASE (Prism15)
  ans = "Prism15"

CASE (Prism18)
  ans = "Prism18"

CASE DEFAULT
  ans = "NONE"

END SELECT
END PROCEDURE ElementName_Prism

!----------------------------------------------------------------------------
!                                                     FaceTopology_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetTopology_Prism
INTEGER(I4B) :: ii, con(9, 5), faceElemType(5), tFaceNodes(5)

CALL GetFaceElemType_Prism1(elemType=elemType, faceElemType=faceElemType, &
                            tFaceNodes=tFaceNodes)

! The nodes of a Prism6 or Prism15 face are the first ones of Prism18
CALL GetFaceConnectivity_Prism(con=con, order=2_I4B)

DO ii = 1, 5
  ans(ii)%nptrs = nptrs(con(1:tFaceNodes(ii), ii))
  ans(ii)%xiDimension = 2
  ans(ii)%name = faceElemType(ii)
END DO
END PROCEDURE FacetTopology_Prism

!----------------------------------------------------------------------------
!                                                     TotalEntities_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalEntities_Prism
ans(2:4) = [9, 5, 1]
ans(1) = TotalNodesInElement_Prism(elemType)
END PROCEDURE TotalEntities_Prism

!----------------------------------------------------------------------------
!                                                 TotalNodesInElements_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalNodesInElement_Prism
SELECT CASE (elemType)
CASE (Prism6)
  ans = 6
CASE (Prism15)
  ans = 15
CASE (Prism18)
  ans = 18
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Prism

!----------------------------------------------------------------------------
!                                                         ElementType_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementType_Prism
SELECT CASE (elemName)
CASE ("Prism", "Prism6")
  ans = Prism6
CASE ("Prism15")
  ans = Prism15
CASE ("Prism18")
  ans = Prism18
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Prism

!----------------------------------------------------------------------------
!                                                        ElementOrder_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Prism
SELECT CASE (elemType)
CASE (Prism6)
  ans = 1
CASE (Prism15)
  ans = 2
CASE (Prism18)
  ans = 2
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementOrder_Prism

!----------------------------------------------------------------------------
!                                                     FacetElements_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Prism1
INTEGER(I4B) :: ii, istart

! total points + total edges
istart = refelem%entityCounts(1) + refelem%entityCounts(2)

DO ii = 1, 5
  CALL SetFacetElement(obj=ans(ii), topo=refelem%topology(istart + ii), &
                       nsd=refelem%nsd, &
                       ipType=refelem%interpolationPointType)
END DO
END PROCEDURE FacetElements_Prism1

!----------------------------------------------------------------------------
!                                                     FacetElements_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Prism2
TYPE(ReferenceTopology_) :: topo(5)
INTEGER(I4B) :: ii, tnodes

tnodes = TotalNodesInElement_Prism(elemType)

IF (tnodes .EQ. 0) THEN
  CALL ErrorMsg(msg="elemType is not a prism", &
                routine="FacetElements_Prism2()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  RETURN
END IF

CALL FacetTopology_Prism(elemType=elemType, nptrs=arange(1_I4B, tnodes), &
                         ans=topo)

DO ii = 1, 5
  CALL SetFacetElement(obj=ans(ii), topo=topo(ii), nsd=nsd, &
                       ipType=Equidistance)
END DO
END PROCEDURE FacetElements_Prism2

!----------------------------------------------------------------------------
!                                                          SetFacetElement
!----------------------------------------------------------------------------

! Builds the reference element of one face from the topology of the face
SUBROUTINE SetFacetElement(obj, topo, nsd, ipType)
  TYPE(ReferenceElement_), INTENT(INOUT) :: obj
  !! reference element of the face
  TYPE(ReferenceTopology_), INTENT(IN) :: topo
  !! topology of the face
  INTEGER(I4B), INTENT(IN) :: nsd
  !! spatial dimension
  INTEGER(I4B), INTENT(IN) :: ipType
  !! interpolation point type

  REAL(DFP), ALLOCATABLE :: xij(:, :)
  INTEGER(I4B) :: ii, tnodes, tedges
  LOGICAL(LGT) :: isTriangle

  isTriangle = topo%name .EQ. Triangle3 .OR. topo%name .EQ. Triangle6

  CALL DEALLOCATE (obj)

  obj%nsd = nsd
  obj%interpolationPointType = ipType
  obj%xiDimension = topo%xiDimension
  obj%name = topo%name

  IF (isTriangle) THEN
    obj%order = ElementOrder_Triangle(topo%name)
    obj%entityCounts = TotalEntities_Triangle(topo%name)
    xij = InterpolationPoint_Triangle(order=obj%order, ipType=ipType, &
                                      layout="VEFC")
  ELSE
    obj%order = ElementOrder_Quadrangle(topo%name)
    obj%entityCounts = TotalEntities_Quadrangle(topo%name)
    xij = InterpolationPoint_Quadrangle(order=obj%order, ipType=ipType, &
                                        layout="VEFC")
  END IF

  tnodes = obj%entityCounts(1)
  tedges = obj%entityCounts(2)

  ! Quadrangle8 has no centre point, which is the last one
  obj%xij = xij(:, 1:tnodes)

  CALL RefTopoReallocate(obj%topology, SUM(obj%entityCounts))

  ! points
  DO ii = 1, tnodes
    obj%topology(ii) = ReferenceTopology(nptrs=topo%nptrs(ii:ii), name=Point)
  END DO

  ! lines
  IF (isTriangle) THEN
    CALL FacetTopology_Triangle(elemType=topo%name, nptrs=topo%nptrs, &
                                ans=obj%topology(tnodes + 1:))
  ELSE
    CALL FacetTopology_Quadrangle(elemType=topo%name, nptrs=topo%nptrs, &
                                  ans=obj%topology(tnodes + 1:))
  END IF

  ! surface
  obj%topology(tnodes + tedges + 1) = &
    ReferenceTopology(nptrs=topo%nptrs, name=topo%name)
END SUBROUTINE SetFacetElement

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate_Ref_Prism
INTEGER(I4B) :: ii, jj
INTEGER(I4B), PARAMETER :: tNodes = 6, tFaces = 5, tEdges = 9, xidim = 3, &
  & max_nodes_face = 4, name = Prism
INTEGER(I4B) :: p1p2(2, tEdges), lloop(max_nodes_face, tFaces), &
  vol(tNodes, 1), faceElemType(tFaces), tFaceNodes(tFaces)
REAL(DFP) :: unit_xij(xidim, tNodes), biunit_xij(xidim, tNodes)

CALL DEALLOCATE (obj)

CALL GetEdgeConnectivity_Prism(con=p1p2, opt=1_I4B, order=1_I4B)
CALL GetFaceConnectivity_Prism(con=lloop, opt=1_I4B, order=1_I4B)
CALL GetFaceElemType_Prism(faceElemType=faceElemType, tFaceNodes=tFaceNodes)

vol(:, 1) = arange(1_I4B, tNodes)

unit_xij = RefCoord_Prism("UNIT")
biunit_xij = RefCoord_Prism("BIUNIT")

IF (PRESENT(xij)) THEN
  obj%xij = xij(:xidim, :tNodes)

  IF (ALL(obj%xij(:xidim, :tNodes) .approxeq.unit_xij)) THEN
    obj%domainName = "UNIT"
  ELSE IF (ALL(obj%xij(:xidim, :tNodes) .approxeq.biunit_xij)) THEN
    obj%domainName = "BIUNIT"
  ELSE
    obj%domainName = "GENERAL"
  END IF

ELSE

  IF (PRESENT(domainName)) THEN
    obj%domainName = UpperCase(domainName)
    IF (obj%domainName .EQ. "UNIT" .OR. obj%domainName .EQ. "BIUNIT") THEN
      obj%xij = RefCoord_Prism(obj%domainName)
    END IF
  ELSE
    obj%domainName = "UNIT"
    obj%xij = RefCoord_Prism(obj%domainName)
  END IF

END IF

obj%entityCounts = [tNodes, tEdges, tFaces, 1_I4B]
obj%xidimension = xidim
obj%name = name
obj%order = 1_I4B
obj%nsd = nsd

ALLOCATE (obj%topology(SUM(obj%entityCounts)))
DO ii = 1, obj%entityCounts(1)
  obj%topology(ii) = ReferenceTopology([ii], Point)
END DO

jj = obj%entityCounts(1)
DO ii = 1, obj%entityCounts(2)
  obj%topology(jj + ii) = ReferenceTopology(p1p2(:, ii), Line2)
END DO

jj = jj + obj%entityCounts(2)
DO ii = 1, obj%entityCounts(3)
  obj%topology(jj + ii) = ReferenceTopology(lloop(1:tFaceNodes(ii), ii), &
                                            faceElemType(ii))
END DO

jj = jj + obj%entityCounts(3)
DO ii = 1, obj%entityCounts(4)
  obj%topology(jj + ii) = ReferenceTopology(vol(:, ii), name)
END DO

obj%highorderElement => highorderElement_Prism
END PROCEDURE Initiate_Ref_Prism

!----------------------------------------------------------------------------
!                                                            ReferencePrism
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Prism
CALL Initiate_Ref_Prism(obj=obj, nsd=NSD, xij=xij, domainName=domainName)
END PROCEDURE Reference_Prism

!----------------------------------------------------------------------------
!                                                     ReferencePrism_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Prism_Pointer
ALLOCATE (obj)
CALL Initiate_Ref_Prism(obj=obj, nsd=NSD, xij=xij, domainName=domainName)
END PROCEDURE Reference_Prism_Pointer

!----------------------------------------------------------------------------
!                                                     HighOrderElement_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE HighOrderElement_Prism
! TODO:
! FIX: #250 Implement HighOrderElement_Prism
END PROCEDURE HighOrderElement_Prism

!----------------------------------------------------------------------------
!                                                              MeasureSimplex
!----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Prism
INTEGER(I4B) :: fm(5, 7), node0(5, 4), order0(5), b, iface

fm = FacetMatrix(refelem)
DO iface = 1, 5
  order0(iface) = fm(iface, 3)
  b = order0(iface) + 3
  node0(iface, 1:order0(iface)) = fm(iface, 4:b)
END DO
CALL POLYHEDRONVOLUME3D(coord=XiJ(1:3, 1:6), &
  & order_max=4, face_num=5,  &
  & node=node0, node_num=6, &
  & order=order0, &
  & ans=ans)
END PROCEDURE Measure_Simplex_Prism

!----------------------------------------------------------------------------
!                                                             Prism_Quality
!----------------------------------------------------------------------------

MODULE PROCEDURE Prism_Quality
! TODO: Implement Prism_Quality
CALL ErrorMsg(msg="This routine is not implemented for prism elements", &
              routine="Prism_Quality()", unitno=stderr, line=__LINE__, &
              file=__FILE__)
ans = 0.0_DFP
END PROCEDURE Prism_Quality

!----------------------------------------------------------------------------
!                                                        PolyhedronVolume3D
!----------------------------------------------------------------------------

MODULE PROCEDURE PolyhedronVolume3D
INTEGER(I4B) :: iFace
INTEGER(I4B) :: n1
INTEGER(I4B) :: n2
INTEGER(I4B) :: n3
INTEGER(I4B) :: v

ans = 0.0_DFP
! Triangulate each iFace.
DO iface = 1, face_num
  n3 = node(iface, order(iface))
  DO v = 1, order(iface) - 2
    n1 = node(iface, v)
    n2 = node(iface, v + 1)
    ans = ans &
          + coord(1, n1) &
          * (coord(2, n2) * coord(3, n3) - coord(2, n3) * coord(3, n2)) &
          + coord(1, n2) &
          * (coord(2, n3) * coord(3, n1) - coord(2, n1) * coord(3, n3)) &
          + coord(1, n3) &
          * (coord(2, n1) * coord(3, n2) - coord(2, n2) * coord(3, n1))
  END DO
END DO
ans = ans / 6.0_DFP
END PROCEDURE PolyhedronVolume3D

!----------------------------------------------------------------------------
!                                                          Refcoord_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE RefCoord_Prism
CHARACTER(1) :: layout

layout = refPrism  ! first letter, or a blank for an empty string

SELECT CASE (layout)
CASE ("B", "b")
  ans(1:3, 1) = [-1.0_DFP, -1.0_DFP, -1.0_DFP]
  ans(1:3, 2) = [1.0_DFP, -1.0_DFP, -1.0_DFP]
  ans(1:3, 3) = [-1.0_DFP, 1.0_DFP, -1.0_DFP]
  ans(1:3, 4) = [-1.0_DFP, -1.0_DFP, 1.0_DFP]
  ans(1:3, 5) = [1.0_DFP, -1.0_DFP, 1.0_DFP]
  ans(1:3, 6) = [-1.0_DFP, 1.0_DFP, 1.0_DFP]

CASE DEFAULT
  ans(1:3, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  ans(1:3, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  ans(1:3, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  ans(1:3, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  ans(1:3, 5) = [1.0_DFP, 0.0_DFP, 1.0_DFP]
  ans(1:3, 6) = [0.0_DFP, 1.0_DFP, 1.0_DFP]
END SELECT
END PROCEDURE RefCoord_Prism

!----------------------------------------------------------------------------
!                                                 GetEdgeConnectivity_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeConnectivity_Prism
INTEGER(I4B) :: order0, tsize, ii, iedge

order0 = 1
IF (PRESENT(order)) order0 = MAX(order, 1_I4B)
tsize = MIN(order0 + 1_I4B, SIZE(con, 1))

con(1:2, 1) = [1, 2]
con(1:2, 2) = [1, 3]
con(1:2, 3) = [1, 4]
con(1:2, 4) = [2, 3]
con(1:2, 5) = [2, 5]
con(1:2, 6) = [3, 6]
con(1:2, 7) = [4, 5]
con(1:2, 8) = [4, 6]
con(1:2, 9) = [5, 6]

! nodes inside the edges
DO iedge = 1, 9
  DO ii = 3, tsize
    con(ii, iedge) = 6 + (iedge - 1) * (order0 - 1) + ii - 2
  END DO
END DO

IF (PRESENT(ncol)) ncol = 9
IF (PRESENT(nrow)) nrow = tsize

END PROCEDURE GetEdgeConnectivity_Prism

!----------------------------------------------------------------------------
!                                                 GetFaceConnectivity_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Prism
INTEGER(I4B), PARAMETER :: faceVert(4, 5) = RESHAPE([ &
                                                    1, 3, 2, 0, &
                                                    2, 3, 6, 5, &
                                                    1, 2, 5, 4, &
                                                    1, 4, 6, 3, &
                                                    4, 5, 6, 0], [4, 5])
!! vertices of each face
INTEGER(I4B), PARAMETER :: tVert(5) = [3, 4, 4, 4, 3]
!! number of vertices of each face
INTEGER(I4B), PARAMETER :: edgeId(6, 6) = RESHAPE([ &
                                                  0, 1, 2, 3, 0, 0, &
                                                  1, 0, 4, 0, 5, 0, &
                                                  2, 4, 0, 0, 0, 6, &
                                                  3, 0, 0, 0, 7, 8, &
                                                  0, 5, 0, 7, 0, 9, &
                                                  0, 0, 6, 8, 9, 0], [6, 6])
!! edge number from its two vertices
INTEGER(I4B), PARAMETER :: centre(5) = [0, 18, 16, 17, 0]
!! node at the centre of each face when the order is 2

INTEGER(I4B) :: order0, tedge, tsize, iface, ii, jj, n, istart, cnt, v1, v2
INTEGER(I4B), ALLOCATABLE :: nodes(:)

order0 = 1
IF (PRESENT(order)) order0 = MAX(order, 1_I4B)
tedge = order0 - 1

! vertices and edge nodes of a quadrangle, and its centre when order is 2
cnt = 4 * order0
IF (order0 .EQ. 2) cnt = 9
ALLOCATE (nodes(cnt))
tsize = MIN(cnt, SIZE(con, 1))

DO iface = 1, 5
  n = tVert(iface)
  nodes = 0
  nodes(1:n) = faceVert(1:n, iface)

  ! nodes on the edges; an edge runs from its lower to its higher vertex
  DO jj = 1, n
    v1 = faceVert(jj, iface)
    v2 = faceVert(MOD(jj, n) + 1, iface)
    istart = 6 + (edgeId(v1, v2) - 1) * tedge
    cnt = n + (jj - 1) * tedge
    DO ii = 1, tedge
      nodes(cnt + ii) = istart + MERGE(ii, tedge + 1 - ii, v1 .LT. v2)
    END DO
  END DO

  IF (order0 .EQ. 2 .AND. n .EQ. 4) nodes(9) = centre(iface)

  con(1:tsize, iface) = nodes(1:tsize)
END DO

IF (PRESENT(ncol)) ncol = 5
IF (PRESENT(nrow)) nrow = tsize

END PROCEDURE GetFaceConnectivity_Prism

!----------------------------------------------------------------------------
!                                                      GetFaceElemType_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Prism1
INTEGER(I4B) :: elemType0, triType, quadType, triNodes, quadNodes

elemType0 = Prism6
IF (PRESENT(elemType)) elemType0 = elemType

SELECT CASE (elemType0)
CASE (Prism6)
  triType = Triangle3
  quadType = Quadrangle4
  triNodes = 3
  quadNodes = 4

CASE (Prism15)
  triType = Triangle6
  quadType = Quadrangle8
  triNodes = 6
  quadNodes = 8

CASE (Prism18)
  triType = Triangle6
  quadType = Quadrangle9
  triNodes = 6
  quadNodes = 9

CASE DEFAULT
  triType = 0
  quadType = 0
  triNodes = 0
  quadNodes = 0
END SELECT

IF (PRESENT(faceElemType)) THEN
  faceElemType(1:5) = [triType, quadType, quadType, quadType, triType]
END IF

IF (PRESENT(tFaceNodes)) THEN
  tFaceNodes(1:5) = [triNodes, quadNodes, quadNodes, quadNodes, triNodes]
END IF
END PROCEDURE GetFaceElemType_Prism1

!----------------------------------------------------------------------------
!                                                      GetFaceElemType_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Prism2
INTEGER(I4B) :: allTypes(5), allNodes(5)

SELECT CASE (localFaceNumber)
CASE (1:5)
  CALL GetFaceElemType_Prism1(elemType=elemType, faceElemType=allTypes, &
                              tFaceNodes=allNodes)
  faceElemType = allTypes(localFaceNumber)
  tFaceNodes = allNodes(localFaceNumber)
CASE DEFAULT
  faceElemType = 0
  tFaceNodes = 0
END SELECT
END PROCEDURE GetFaceElemType_Prism2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
