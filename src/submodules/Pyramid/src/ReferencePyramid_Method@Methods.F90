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
! summary:         This submodule contians methods for [[ReferencePyramid_]]

SUBMODULE(ReferencePyramid_Method) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE ArangeUtility, ONLY: Arange
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: TypeLineNameOpt
USE BaseType, ONLY: TypePointNameOpt
USE BaseType, ONLY: TypePyramidNameOpt
USE BaseType, ONLY: TypeQuadrangleNameOpt
USE BaseType, ONLY: TypeTriangleNameOpt
USE ErrorHandling, ONLY: ErrorMsg
USE GlobalData, ONLY: stderr
USE ProductUtility, ONLY: VectorProduct
USE PyramidInterpolationUtility, ONLY: FacetConnectivity_Pyramid
USE PyramidInterpolationUtility, ONLY: InterpolationPoint_Pyramid
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: FacetMatrix
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceElement_Method, ONLY: RefTopoReallocate
USE ReferenceHexahedron_Method, ONLY: Contains_Point_Hexahedron
USE ReferencePrism_Method, ONLY: PolyhedronVolume3D
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                       ElementName_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Pyramid
SELECT CASE (elemType)
CASE (TypePyramidNameOpt%Pyramid5)
  ans = "Pyramid5"

CASE (TypePyramidNameOpt%Pyramid13)
  ans = "Pyramid13"

CASE (TypePyramidNameOpt%Pyramid14)
  ans = "Pyramid14"

CASE default
  ans = "NONE"
END SELECT
END PROCEDURE ElementName_Pyramid

!----------------------------------------------------------------------------
!                                                     FaceTopology_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetTopology_Pyramid
INTEGER(I4B) :: ii, con(9, 5), faceElemType(5), tFaceNodes(5)

CALL GetFaceElemType_Pyramid1(elemType=elemType, faceElemType=faceElemType, &
                              tFaceNodes=tFaceNodes)

! Faces in the order of GetFaceConnectivity_Pyramid. The nodes of a Pyramid5
! or Pyramid13 face are the first ones of the Pyramid14 face.
con = 0
con(1:9, 1) = [1, 4, 3, 2, 7, 11, 9, 6, 14]
con(1:6, 2) = [2, 3, 5, 9, 12, 10]
con(1:6, 3) = [3, 4, 5, 11, 13, 12]
con(1:6, 4) = [1, 5, 4, 8, 13, 7]
con(1:6, 5) = [1, 2, 5, 6, 10, 8]

DO ii = 1, 5
  ans(ii)%nptrs = nptrs(con(1:tFaceNodes(ii), ii))
  ans(ii)%xiDimension = 2
  ans(ii)%name = faceElemType(ii)
END DO
END PROCEDURE FacetTopology_Pyramid

!----------------------------------------------------------------------------
!                                                     TotalEntities_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalEntities_Pyramid
ans(2:4) = [8, 5, 1]
ans(1) = TotalNodesInElement_Pyramid(elemType)
END PROCEDURE TotalEntities_Pyramid

!----------------------------------------------------------------------------
!                                               TotalNodesInElements_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalNodesInElement_Pyramid
SELECT CASE (elemType)
CASE (TypePyramidNameOpt%Pyramid5)
  ans = 5

CASE (TypePyramidNameOpt%Pyramid13)
  ans = 13

CASE (TypePyramidNameOpt%Pyramid14)
  ans = 14

CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Pyramid

!----------------------------------------------------------------------------
!                                                        ElementType_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementType_Pyramid
SELECT CASE (elemName)
CASE ("Pyramid", "Pyramid5")
  ans = TypePyramidNameOpt%Pyramid5
CASE ("Pyramid13")
  ans = TypePyramidNameOpt%Pyramid13
CASE ("Pyramid14")
  ans = TypePyramidNameOpt%Pyramid14
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Pyramid

!----------------------------------------------------------------------------
!                                                       ElementOrder_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Pyramid
SELECT CASE (elemType)
CASE (TypePyramidNameOpt%Pyramid5)
  ans = 1

CASE (TypePyramidNameOpt%Pyramid13)
  ans = 2

CASE (TypePyramidNameOpt%Pyramid14)
  ans = 2

CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementOrder_Pyramid

!----------------------------------------------------------------------------
!                                                     FacetElements_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Pyramid1
! TODO: Implement FacetElements_Pyramid1
CALL NotImplementedMsg(routine="FacetElements_Pyramid1()")
END PROCEDURE FacetElements_Pyramid1

!----------------------------------------------------------------------------
!                                                     FacetElements_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Pyramid2
! TODO: Implement FacetElements_Pyramid2
CALL NotImplementedMsg(routine="FacetElements_Pyramid2()")
END PROCEDURE FacetElements_Pyramid2

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate_Ref_Pyramid
INTEGER(I4B) :: ii, jj
INTEGER(I4B), PARAMETER :: tNodes = 5, tFaces = 5, tEdges = 8, xidim = 3, &
  & max_nodes_face = 4, name = TypePyramidNameOpt%Pyramid
INTEGER(I4B) :: p1p2(2, tEdges), lloop(max_nodes_face + 2, tFaces), &
  & vol(tNodes, 1)
REAL(DFP) :: unit_xij(xidim, tNodes), biunit_xij(xidim, tNodes)

CALL DEALLOCATE (obj)

CALL GetEdgeConnectivity_Pyramid(con=p1p2, opt=1_I4B, order=1_I4B)

! row 1: number of nodes, row 2: element type, rows 3 to 6: nodes
lloop = FacetConnectivity_Pyramid(baseInterpol="LAGRANGE", &
                                  baseContinuity="H1")

vol(:, 1) = Arange(1_I4B, tNodes)

unit_xij = RefCoord_Pyramid("UNIT")
biunit_xij = RefCoord_Pyramid("BIUNIT")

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
      obj%xij = RefCoord_Pyramid(obj%domainName)
    END IF
  ELSE
    obj%domainName = "UNIT"
    obj%xij = RefCoord_Pyramid(obj%domainName)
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
  obj%topology(jj + ii) = ReferenceTopology(  &
    & lloop(2 + 1:2 + lloop(1, ii), ii), lloop(2, ii))
END DO

jj = jj + obj%entityCounts(3)
DO ii = 1, obj%entityCounts(4)
  obj%topology(jj + ii) = ReferenceTopology(vol(:, ii), name)
END DO

obj%highorderElement => HighOrderElement_Pyramid
END PROCEDURE Initiate_Ref_Pyramid

!----------------------------------------------------------------------------
!                                                      ReferencePyramid
!----------------------------------------------------------------------------
MODULE PROCEDURE Reference_Pyramid
CALL Initiate_Ref_Pyramid(obj=obj, nsd=NSD, xij=xij, domainName=domainName)
END PROCEDURE Reference_Pyramid

!----------------------------------------------------------------------------
!                                                      ReferencePyramid
!----------------------------------------------------------------------------
MODULE PROCEDURE Reference_Pyramid_Pointer
ALLOCATE (obj)
CALL Initiate_Ref_Pyramid(obj=obj, nsd=NSD, xij=xij, domainName=domainName)
END PROCEDURE Reference_Pyramid_Pointer

!----------------------------------------------------------------------------
!                                                             LagrangeElement
!----------------------------------------------------------------------------

MODULE PROCEDURE HighOrderElement_Pyramid
INTEGER(I4B), PARAMETER :: names(2) = [TypePyramidNameOpt%Pyramid5, &
                                       TypePyramidNameOpt%Pyramid14]
!! name of the pyramid, from its order
INTEGER(I4B), PARAMETER :: edgeNames(2) = [TypeLineNameOpt%Line2, &
                                           TypeLineNameOpt%Line3]
!! name of the edges, from the order of the pyramid
INTEGER(I4B) :: edgecon(3, 8), facecon(9, 5), faceElemType(5), &
                tFaceNodes(5), ii, jj, tnodes

CALL DEALLOCATE (obj)

IF (order .LT. 1 .OR. order .GT. SIZE(names)) THEN
  CALL ErrorMsg(msg="only orders 1 and 2 are supported", &
                routine="HighOrderElement_Pyramid()", unitno=stderr, &
                line=__LINE__, file=__FILE__)
  RETURN
END IF

tnodes = TotalNodesInElement_Pyramid(names(order))
obj%xij = InterpolationPoint_Pyramid(order=order, ipType=ipType, &
                                     layout="VEFC", &
                                     xij=refelem%xij(1:3, 1:5))

IF (SIZE(obj%xij, 2) .NE. tnodes) THEN
  CALL DEALLOCATE (obj)
  CALL ErrorMsg(msg="ipType has no interpolation points for a pyramid", &
                routine="HighOrderElement_Pyramid()", unitno=stderr, &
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
obj%entityCounts = TotalEntities_Pyramid(obj%name)

CALL RefTopoReallocate(obj%topology, SUM(obj%entityCounts))

! points
DO ii = 1, tnodes
  obj%topology(ii) = ReferenceTopology([ii], TypePointNameOpt%Point)
END DO

! lines
CALL GetEdgeConnectivity_Pyramid(con=edgecon, order=order)
jj = tnodes
DO ii = 1, obj%entityCounts(2)
  obj%topology(jj + ii) = ReferenceTopology( &
                          nptrs=edgecon(1:order + 1, ii), &
                          name=edgeNames(order))
END DO

! faces
CALL GetFaceElemType_Pyramid(faceElemType=faceElemType, &
                             tFaceNodes=tFaceNodes, elemType=obj%name)
CALL GetFaceConnectivity_Pyramid(con=facecon, order=order)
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
END PROCEDURE HighOrderElement_Pyramid

!-----------------------------------------------------------------------------
!                                                              MeasureSimplex
!-----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Pyramid
INTEGER(I4B) :: FM(5, 7), Node0(5, 4), Order0(5), iFace, b

FM = FacetMatrix(RefElem)

DO iFace = 1, 5
  Order0(iFace) = FM(iFace, 3)
  b = Order0(iFace) + 3
  Node0(iFace, 1:Order0(iFace)) = FM(iFace, 4:b)
END DO

CALL PolyhedronVolume3D(coord=XiJ(1:3, 1:5), &
  & order_max=4, face_num=5,  &
  & node=Node0, node_num=5, &
  & order=Order0, &
  & ans=ans)

END PROCEDURE Measure_Simplex_Pyramid

!----------------------------------------------------------------------------
!                                                      Contains_Point_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains_Point_Pyramid
INTEGER(I4B), PARAMETER :: hexVert(8) = [1, 2, 3, 4, 5, 5, 5, 5]
!! a hexahedron with a collapsed top face

ans = Contains_Point_Hexahedron(refelem=refelem, xij=xij(1:3, hexVert), x=x)
END PROCEDURE Contains_Point_Pyramid

!----------------------------------------------------------------------------
!                                                             Quality_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE Quality_Pyramid
INTEGER(I4B), PARAMETER :: corners(3, 4) = RESHAPE( &
                           [2, 4, 5, 3, 1, 5, 4, 2, 5, 1, 3, 5], [3, 4])
!! vertices next to each base vertex: two on the base, then the apex; the
!! order gives a positive Jacobian
INTEGER(I4B), PARAMETER :: edges(2, 8) = RESHAPE( &
                           [1, 2, 2, 3, 3, 4, 4, 1, &
                            1, 5, 2, 5, 3, 5, 4, 5], [2, 8])
!! vertices of each edge, the first four are on the base
REAL(DFP), PARAMETER :: baseAngle = ACOS(1.0_DFP / SQRT(3.0_DFP))
!! angle between the base and a triangle of a regular pyramid
REAL(DFP), PARAMETER :: sideAngle = ACOS(-1.0_DFP / 3.0_DFP)
!! angle between two triangles of a regular pyramid

INTEGER(I4B) :: ii
REAL(DFP) :: x(3, 5), a(3), b(3), c(3), ab(3), bc(3), ca(3)
REAL(DFP) :: elen(8), ang(3, 4), sj(4), vol, surf, denom

ans = 0.0_DFP
x = xij(1:3, 1:5)

DO ii = 1, 8
  elen(ii) = NORM2(x(:, edges(2, ii)) - x(:, edges(1, ii)))
END DO

! The three edges at a base vertex span three planes. The base can be
! warped, so each vertex has its own angles with the base. The apex adds
! no new angles, because the triangles are flat.
DO ii = 1, 4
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
  ans = Measure_Simplex_Pyramid(refelem, xij)

CASE (QualityMeasure%maxAngle)
  ans = MAXVAL(ang)

CASE (QualityMeasure%minAngle)
  ans = MINVAL(ang)

CASE (QualityMeasure%AngleRatio)
  ans = MIN(MINVAL(ang(1:2, :)) / baseAngle, MINVAL(ang(3, :)) / sideAngle)

CASE (QualityMeasure%EdgeRatio)
  IF (MAXVAL(elen) .GT. 0.0_DFP) ans = MINVAL(elen) / MAXVAL(elen)

CASE (QualityMeasure%AspectRatio)
  vol = ABS(Measure_Simplex_Pyramid(refelem, xij))
  ! half the cross product of the two diagonals, or of two edges
  surf = 0.5_DFP * NORM2(VectorProduct(x(:, 3) - x(:, 1), &
                                       x(:, 4) - x(:, 2)))
  DO ii = 1, 4
    a = x(:, edges(1, ii)) - x(:, 5)
    b = x(:, edges(2, ii)) - x(:, 5)
    surf = surf + 0.5_DFP * NORM2(VectorProduct(a, b))
  END DO

  IF (vol .GT. 0.0_DFP) THEN
    ans = MAXVAL(elen) * surf &
          / ((3.0_DFP * SQRT(2.0_DFP) * (1.0_DFP + SQRT(3.0_DFP))) * vol)
  ELSE
    ans = HUGE(ans)
  END IF

CASE (QualityMeasure%ScaledJacobian)
  ! a tall pyramid would give more than 1
  ans = MIN(SQRT(2.0_DFP) * MINVAL(sj), 1.0_DFP)

CASE DEFAULT
  ! RadiusRatio and unknown measures are not defined for a pyramid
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

END PROCEDURE Quality_Pyramid

!----------------------------------------------------------------------------
!                                                          RefCoord_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE RefCoord_Pyramid
CHARACTER(1) :: layout

layout = refPyramid  ! first letter, or a blank for an empty string

SELECT CASE (layout)
CASE ("U", "u")
  ans(1:3, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  ans(1:3, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  ans(1:3, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  ans(1:3, 4) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  ans(1:3, 5) = [0.5_DFP, 0.5_DFP, 1.0_DFP]

CASE DEFAULT
  ans(1:3, 1) = [-1.0_DFP, -1.0_DFP, 0.0_DFP]
  ans(1:3, 2) = [1.0_DFP, -1.0_DFP, 0.0_DFP]
  ans(1:3, 3) = [1.0_DFP, 1.0_DFP, 0.0_DFP]
  ans(1:3, 4) = [-1.0_DFP, 1.0_DFP, 0.0_DFP]
  ans(1:3, 5) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
END SELECT
END PROCEDURE RefCoord_Pyramid

!----------------------------------------------------------------------------
!                                               GetEdgeConnectivity_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeConnectivity_Pyramid
INTEGER(I4B) :: order0, tsize, ii, iedge

order0 = 1
IF (PRESENT(order)) order0 = MAX(order, 1_I4B)
tsize = MIN(order0 + 1_I4B, SIZE(con, 1))

con(1:2, 1) = [1, 2]
con(1:2, 2) = [1, 4]
con(1:2, 3) = [1, 5]
con(1:2, 4) = [2, 3]
con(1:2, 5) = [2, 5]
con(1:2, 6) = [3, 4]
con(1:2, 7) = [3, 5]
con(1:2, 8) = [4, 5]

! nodes inside the edges
DO iedge = 1, 8
  DO ii = 3, tsize
    con(ii, iedge) = 5 + (iedge - 1) * (order0 - 1) + ii - 2
  END DO
END DO

IF (PRESENT(nrow)) nrow = tsize
IF (PRESENT(ncol)) ncol = 8
END PROCEDURE GetEdgeConnectivity_Pyramid

!----------------------------------------------------------------------------
!                                               GetFaceConnectivity_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Pyramid
INTEGER(I4B), PARAMETER :: faceVert(4, 5) = RESHAPE([ &
                                                    1, 4, 3, 2, &
                                                    2, 3, 5, 0, &
                                                    3, 4, 5, 0, &
                                                    1, 5, 4, 0, &
                                                    1, 2, 5, 0], [4, 5])
!! vertices of each face
INTEGER(I4B), PARAMETER :: tVert(5) = [4, 3, 3, 3, 3]
!! number of vertices of each face
INTEGER(I4B), PARAMETER :: edgeId(5, 5) = RESHAPE([ &
                                                  0, 1, 0, 2, 3, &
                                                  1, 0, 4, 0, 5, &
                                                  0, 4, 0, 6, 7, &
                                                  2, 0, 6, 0, 8, &
                                                  3, 5, 7, 8, 0], [5, 5])
!! edge number from its two vertices

INTEGER(I4B) :: order0, tedge, tsize, iface, ii, jj, n, istart, cnt, v1, &
                v2, inface
INTEGER(I4B), ALLOCATABLE :: nodes(:)

order0 = 1
IF (PRESENT(order)) order0 = MAX(order, 1_I4B)
tedge = order0 - 1

! the quadrangle has the largest number of nodes
cnt = (order0 + 1)**2
ALLOCATE (nodes(cnt))
tsize = MIN(cnt, SIZE(con, 1))

! last node before the nodes inside the current face
inface = 5 + 8 * tedge

DO iface = 1, 5
  n = tVert(iface)
  nodes = 0
  nodes(1:n) = faceVert(1:n, iface)

  ! nodes on the edges; an edge runs from its lower to its higher vertex
  DO jj = 1, n
    v1 = faceVert(jj, iface)
    v2 = faceVert(MOD(jj, n) + 1, iface)
    istart = 5 + (edgeId(v1, v2) - 1) * tedge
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

IF (PRESENT(nrow)) nrow = tsize
IF (PRESENT(ncol)) ncol = 5
END PROCEDURE GetFaceConnectivity_Pyramid

!----------------------------------------------------------------------------
!                                               GetFaceElemType_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Pyramid1
INTEGER(I4B) :: elemType0, triType, quadType, triNodes, quadNodes

elemType0 = TypePyramidNameOpt%Pyramid5
IF (PRESENT(elemType)) elemType0 = elemType

SELECT CASE (elemType0)
CASE (TypePyramidNameOpt%Pyramid5)
  quadType = TypeQuadrangleNameOpt%Quadrangle4
  triType = TypeTriangleNameOpt%Triangle3
  quadNodes = 4
  triNodes = 3

CASE (TypePyramidNameOpt%Pyramid13)
  quadType = TypeQuadrangleNameOpt%Quadrangle8
  triType = TypeTriangleNameOpt%Triangle6
  quadNodes = 8
  triNodes = 6

CASE (TypePyramidNameOpt%Pyramid14)
  quadType = TypeQuadrangleNameOpt%Quadrangle9
  triType = TypeTriangleNameOpt%Triangle6
  quadNodes = 9
  triNodes = 6

CASE DEFAULT
  quadType = 0
  triType = 0
  quadNodes = 0
  triNodes = 0
END SELECT

IF (PRESENT(faceElemType)) THEN
  faceElemType(1:5) = [quadType, triType, triType, triType, triType]
END IF

IF (PRESENT(tFaceNodes)) THEN
  tFaceNodes(1:5) = [quadNodes, triNodes, triNodes, triNodes, triNodes]
END IF
END PROCEDURE GetFaceElemType_Pyramid1

!----------------------------------------------------------------------------
!                                               GetFaceElemType_Pyramid
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Pyramid2
INTEGER(I4B) :: allTypes(5), allNodes(5)

SELECT CASE (localFaceNumber)
CASE (1:5)
  CALL GetFaceElemType_Pyramid1(elemType=elemType, faceElemType=allTypes, &
                                tFaceNodes=allNodes)
  faceElemType = allTypes(localFaceNumber)
  tFaceNodes = allNodes(localFaceNumber)
CASE DEFAULT
  faceElemType = 0
  tFaceNodes = 0
END SELECT
END PROCEDURE GetFaceElemType_Pyramid2

!----------------------------------------------------------------------------
!                                                          NotImplementedMsg
!----------------------------------------------------------------------------

!> Prints an error to `stderr`: the routine is not implemented yet.

SUBROUTINE NotImplementedMsg(routine)
  CHARACTER(*), INTENT(IN) :: routine
  !! name of the calling routine
  CALL ErrorMsg(msg="This routine is not implemented for pyramid elements", &
                routine=routine, unitno=stderr, line=__LINE__, &
                file=__FILE__)
END SUBROUTINE NotImplementedMsg

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
