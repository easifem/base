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
USE ArangeUtility, ONLY: Arange
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: TypeLineNameOpt
USE BaseType, ONLY: TypePointNameOpt
USE BaseType, ONLY: TypePrismNameOpt
USE BaseType, ONLY: TypeQuadrangleNameOpt
USE BaseType, ONLY: TypeTriangleNameOpt
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE PrismInterpolationUtility, ONLY: InterpolationPoint_Prism
USE ProductUtility, ONLY: VectorProduct
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: FacetMatrix
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceElement_Method, ONLY: RefTopoReallocate
USE ReferenceHexahedron_Method, ONLY: Contains_Point_Hexahedron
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
CASE (TypePrismNameOpt%Prism6)
  ans = "Prism6"

CASE (TypePrismNameOpt%Prism15)
  ans = "Prism15"

CASE (TypePrismNameOpt%Prism18)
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
CASE (TypePrismNameOpt%Prism6)
  ans = 6
CASE (TypePrismNameOpt%Prism15)
  ans = 15
CASE (TypePrismNameOpt%Prism18)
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
  ans = TypePrismNameOpt%Prism6
CASE ("Prism15")
  ans = TypePrismNameOpt%Prism15
CASE ("Prism18")
  ans = TypePrismNameOpt%Prism18
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Prism

!----------------------------------------------------------------------------
!                                                        ElementOrder_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Prism
SELECT CASE (elemType)
CASE (TypePrismNameOpt%Prism6)
  ans = 1
CASE (TypePrismNameOpt%Prism15)
  ans = 2
CASE (TypePrismNameOpt%Prism18)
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

CALL FacetTopology_Prism(elemType=elemType, nptrs=Arange(1_I4B, tnodes), &
                         ans=topo)

DO ii = 1, 5
  CALL SetFacetElement(obj=ans(ii), topo=topo(ii), nsd=nsd, &
                       ipType=TypeInterpolationOpt%Equidistance)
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

  isTriangle = topo%name .EQ. TypeTriangleNameOpt%Triangle3 .OR. &
               topo%name .EQ. TypeTriangleNameOpt%Triangle6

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
    obj%topology(ii) = ReferenceTopology(nptrs=topo%nptrs(ii:ii), &
                                         name=TypePointNameOpt%Point)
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
  & max_nodes_face = 4, name = TypePrismNameOpt%Prism
INTEGER(I4B) :: p1p2(2, tEdges), lloop(max_nodes_face, tFaces), &
  vol(tNodes, 1), faceElemType(tFaces), tFaceNodes(tFaces)
REAL(DFP) :: unit_xij(xidim, tNodes), biunit_xij(xidim, tNodes)

CALL DEALLOCATE (obj)

CALL GetEdgeConnectivity_Prism(con=p1p2, opt=1_I4B, order=1_I4B)
CALL GetFaceConnectivity_Prism(con=lloop, order=1_I4B)
CALL GetFaceElemType_Prism(faceElemType=faceElemType, tFaceNodes=tFaceNodes)

vol(:, 1) = Arange(1_I4B, tNodes)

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
  obj%topology(ii) = ReferenceTopology([ii], TypePointNameOpt%Point)
END DO

jj = obj%entityCounts(1)
DO ii = 1, obj%entityCounts(2)
  obj%topology(jj + ii) = ReferenceTopology(p1p2(:, ii), &
                                            TypeLineNameOpt%Line2)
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

obj%highorderElement => HighOrderElement_Prism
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
INTEGER(I4B), PARAMETER :: names(2) = [TypePrismNameOpt%Prism6, &
                                       TypePrismNameOpt%Prism18]
!! name of the prism, from its order
INTEGER(I4B), PARAMETER :: edgeNames(2) = [TypeLineNameOpt%Line2, &
                                           TypeLineNameOpt%Line3]
!! name of the edges, from the order of the prism
INTEGER(I4B) :: edgecon(3, 9), facecon(9, 5), faceElemType(5), &
                tFaceNodes(5), ii, jj, tnodes

CALL DEALLOCATE (obj)

IF (order .LT. 1 .OR. order .GT. SIZE(names)) THEN
  CALL ErrorMsg(msg="only orders 1 and 2 are supported", &
                routine="HighOrderElement_Prism()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  RETURN
END IF

tnodes = TotalNodesInElement_Prism(names(order))
obj%xij = InterpolationPoint_Prism(order=order, ipType=ipType, &
                                   layout="VEFC", xij=refelem%xij(1:3, 1:6))

IF (SIZE(obj%xij, 2) .NE. tnodes) THEN
  CALL DEALLOCATE (obj)
  CALL ErrorMsg(msg="ipType has no interpolation points for a prism", &
                routine="HighOrderElement_Prism()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  RETURN
END IF

obj%domainName = refelem%domainName
obj%nsd = refelem%nsd
obj%highOrderElement => refelem%highOrderElement
obj%order = order
obj%xiDimension = refelem%xiDimension
obj%interpolationPointType = ipType
obj%name = names(order)
obj%entityCounts = TotalEntities_Prism(obj%name)

CALL RefTopoReallocate(obj%topology, SUM(obj%entityCounts))

! points
DO ii = 1, tnodes
  obj%topology(ii) = ReferenceTopology([ii], TypePointNameOpt%Point)
END DO

! lines
CALL GetEdgeConnectivity_Prism(con=edgecon, order=order)
jj = tnodes
DO ii = 1, obj%entityCounts(2)
  obj%topology(jj + ii) = ReferenceTopology( &
                          nptrs=edgecon(1:order + 1, ii), &
                          name=edgeNames(order))
END DO

! faces
CALL GetFaceElemType_Prism(faceElemType=faceElemType, &
                           tFaceNodes=tFaceNodes, elemType=obj%name)
CALL GetFaceConnectivity_Prism(con=facecon, order=order)
jj = jj + obj%entityCounts(2)
DO ii = 1, obj%entityCounts(3)
  obj%topology(jj + ii) = ReferenceTopology( &
                          nptrs=facecon(1:tFaceNodes(ii), ii), &
                          name=faceElemType(ii))
END DO

! cell
jj = jj + obj%entityCounts(3)
obj%topology(jj + 1) = ReferenceTopology(nptrs=Arange(1_I4B, tnodes), &
                                         name=obj%name)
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
!                                                             Quality_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE Quality_Prism
INTEGER(I4B), PARAMETER :: corners(3, 6) = RESHAPE( &
                           [2, 3, 4, 3, 1, 5, 1, 2, 6, &
                            6, 5, 1, 4, 6, 2, 5, 4, 3], [3, 6])
!! vertices next to each vertex: two on its triangle, then the one on the
!! other triangle; the order gives a positive Jacobian
INTEGER(I4B), PARAMETER :: edges(2, 9) = RESHAPE( &
                           [1, 2, 1, 3, 1, 4, 2, 3, 2, 5, 3, 6, &
                            4, 5, 4, 6, 5, 6], [2, 9])
!! vertices of each edge
REAL(DFP), PARAMETER :: rightAngle = ACOS(0.0_DFP)
!! angle between a triangle and a quadrangle of a regular prism
REAL(DFP), PARAMETER :: sideAngle = ACOS(0.5_DFP)
!! angle between two quadrangles of a regular prism

INTEGER(I4B) :: ii
REAL(DFP) :: x(3, 6), a(3), b(3), c(3), ab(3), bc(3), ca(3)
REAL(DFP) :: elen(9), ang(3, 6), sj(6), vol, surf, denom

ans = 0.0_DFP
x = xij(1:3, 1:6)

DO ii = 1, 9
  elen(ii) = NORM2(x(:, edges(2, ii)) - x(:, edges(1, ii)))
END DO

! The three edges at a vertex span three planes. A quadrangle can be
! warped, so each vertex has its own dihedral angles.
DO ii = 1, 6
  a = x(:, corners(1, ii)) - x(:, ii)
  b = x(:, corners(2, ii)) - x(:, ii)
  c = x(:, corners(3, ii)) - x(:, ii)
  ab = VectorProduct(a, b)
  bc = VectorProduct(b, c)
  ca = VectorProduct(c, a)

  ang(1, ii) = Dihedral(ab, -ca)
  ang(2, ii) = Dihedral(-ab, bc)
  ang(3, ii) = Dihedral(ca, -bc)

  denom = NORM2(a) * NORM2(b) * NORM2(c)
  sj(ii) = 0.0_DFP
  IF (denom .GT. 0.0_DFP) sj(ii) = DOT_PRODUCT(ab, c) / denom
END DO

SELECT CASE (measure)
CASE (QualityMeasure%area)
  ans = Measure_Simplex_Prism(refelem, xij)

CASE (QualityMeasure%maxAngle)
  ans = MAXVAL(ang)

CASE (QualityMeasure%minAngle)
  ans = MINVAL(ang)

CASE (QualityMeasure%AngleRatio)
  ans = MIN(MINVAL(ang(1:2, :)) / rightAngle, MINVAL(ang(3, :)) / sideAngle)

CASE (QualityMeasure%EdgeRatio)
  IF (MAXVAL(elen) .GT. 0.0_DFP) ans = MINVAL(elen) / MAXVAL(elen)

CASE (QualityMeasure%AspectRatio)
  vol = ABS(Measure_Simplex_Prism(refelem, xij))
  ! half the cross product of two edges, or of the two diagonals
  surf = 0.5_DFP * (NORM2(VectorProduct(x(:, 2) - x(:, 1), &
                                        x(:, 3) - x(:, 1))) &
                    + NORM2(VectorProduct(x(:, 5) - x(:, 4), &
                                          x(:, 6) - x(:, 4))) &
                    + NORM2(VectorProduct(x(:, 6) - x(:, 2), &
                                          x(:, 5) - x(:, 3))) &
                    + NORM2(VectorProduct(x(:, 5) - x(:, 1), &
                                          x(:, 4) - x(:, 2))) &
                    + NORM2(VectorProduct(x(:, 6) - x(:, 1), &
                                          x(:, 3) - x(:, 4))))
  IF (vol .GT. 0.0_DFP) THEN
    ans = MAXVAL(elen) * surf &
          / ((2.0_DFP + 4.0_DFP * SQRT(3.0_DFP)) * vol)
  ELSE
    ans = HUGE(ans)
  END IF

CASE (QualityMeasure%ScaledJacobian)
  ans = 2.0_DFP * MINVAL(sj) / SQRT(3.0_DFP)

CASE DEFAULT
  ! RadiusRatio and unknown measures are not defined for a prism
  ans = 0.0_DFP

END SELECT

CONTAINS

! Angle between two planes from their normals. ATAN2 stays accurate for
! angles close to 0 and pi.
PURE FUNCTION Dihedral(n1, n2) RESULT(angle)
  REAL(DFP), INTENT(IN) :: n1(3)
  !! normal of the first plane
  REAL(DFP), INTENT(IN) :: n2(3)
  !! normal of the second plane
  REAL(DFP) :: angle
  !! angle in radians, 0 if a normal is zero

  angle = 0.0_DFP
  IF (NORM2(n1) .GT. 0.0_DFP .AND. NORM2(n2) .GT. 0.0_DFP) THEN
    angle = ATAN2(NORM2(VectorProduct(n1, n2)), DOT_PRODUCT(n1, n2))
  END IF
END FUNCTION Dihedral

END PROCEDURE Quality_Prism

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
!                                                        Contains_Point_Prism
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains_Point_Prism
INTEGER(I4B), PARAMETER :: hexVert(8) = [1, 2, 3, 3, 4, 5, 6, 6]
!! a hexahedron with two collapsed edges

ans = Contains_Point_Hexahedron(refelem=refelem, xij=xij(1:3, hexVert), x=x)
END PROCEDURE Contains_Point_Prism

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
INTEGER(I4B), PARAMETER :: faceSeq(5) = [1, 5, 3, 4, 2]
!! order in which EquidistancePoint_Prism lists the nodes inside the faces

INTEGER(I4B) :: order0, tedge, tsize, iface, ii, jj, kk, n, istart, cnt, &
                v1, v2, inface
INTEGER(I4B), ALLOCATABLE :: nodes(:)

order0 = 1
IF (PRESENT(order)) order0 = MAX(order, 1_I4B)
tedge = order0 - 1

! a quadrangle has the largest number of nodes
cnt = (order0 + 1)**2
ALLOCATE (nodes(cnt))
tsize = MIN(cnt, SIZE(con, 1))

! last node before the nodes inside the current face
inface = 6 + 9 * tedge

DO kk = 1, 5
  iface = faceSeq(kk)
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

  ! nodes inside the face
  cnt = tedge * tedge
  IF (n .EQ. 3) cnt = tedge * (tedge - 1) / 2
  DO ii = 1, cnt
    nodes(n + n * tedge + ii) = inface + ii
  END DO
  inface = inface + cnt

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

elemType0 = TypePrismNameOpt%Prism6
IF (PRESENT(elemType)) elemType0 = elemType

SELECT CASE (elemType0)
CASE (TypePrismNameOpt%Prism6)
  triType = TypeTriangleNameOpt%Triangle3
  quadType = TypeQuadrangleNameOpt%Quadrangle4
  triNodes = 3
  quadNodes = 4

CASE (TypePrismNameOpt%Prism15)
  triType = TypeTriangleNameOpt%Triangle6
  quadType = TypeQuadrangleNameOpt%Quadrangle8
  triNodes = 6
  quadNodes = 8

CASE (TypePrismNameOpt%Prism18)
  triType = TypeTriangleNameOpt%Triangle6
  quadType = TypeQuadrangleNameOpt%Quadrangle9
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
