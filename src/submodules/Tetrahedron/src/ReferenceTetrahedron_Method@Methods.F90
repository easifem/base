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
! summary:  This submodule contains methods for [[ReferenceTetrahedron_]]

SUBMODULE(ReferenceTetrahedron_Method) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE ArangeUtility, ONLY: Arange
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: TypeLineNameOpt
USE BaseType, ONLY: TypePointNameOpt
USE BaseType, ONLY: TypeTetrahedronNameOpt
USE BaseType, ONLY: TypeTriangleNameOpt
USE InputUtility, ONLY: Input
USE InvUtility, ONLY: Det
USE MiscUtility, ONLY: Int2Str
USE ProductUtility, ONLY: VectorProduct
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceElement_Method, ONLY: RefTopoReallocate
USE ReferenceLine_Method, ONLY: ElementType_Line
USE ReferenceTriangle_Method, ONLY: ElementOrder_Triangle
USE ReferenceTriangle_Method, ONLY: FacetTopology_Triangle
USE ReferenceTriangle_Method, ONLY: TotalEntities_Triangle
USE StringUtility, ONLY: UpperCase
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: LagrangeDOF_Tetrahedron
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                     ElementName_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Tetrahedron

SELECT CASE (elemType)
CASE (TypeTetrahedronNameOpt%Tetrahedron4)
  ans = "Tetrahedron4"

CASE (TypeTetrahedronNameOpt%Tetrahedron10)
  ans = "Tetrahedron10"

CASE (TypeTetrahedronNameOpt%Tetrahedron20)
  ans = "Tetrahedron20"

CASE (TypeTetrahedronNameOpt%Tetrahedron35)
  ans = "Tetrahedron35"

CASE (TypeTetrahedronNameOpt%Tetrahedron56)
  ans = "Tetrahedron56"

CASE DEFAULT
  ans = "NONE"

END SELECT

END PROCEDURE ElementName_Tetrahedron

!----------------------------------------------------------------------------
!                                                 FacetTopology_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetTopology_Tetrahedron
INTEGER(I4B) :: ii, faceElemType(4), tFaceNodes(4)
INTEGER(I4B), ALLOCATABLE :: con(:, :)

CALL GetFaceElemType_Tetrahedron(faceElemType=faceElemType,  &
  & elemType = elemType, tFaceNodes = tFaceNodes)

CALL Reallocate(con, tFaceNodes(1), 4)

ii = ElementOrder_Tetrahedron(elemType=elemType)
CALL GetFaceConnectivity_Tetrahedron(con=con, order=ii)

DO ii = 1, 4
  ans(ii)%nptrs = nptrs(con(:, ii))
  ans(ii)%xiDimension = 2
  ans(ii)%name = faceElemType(ii)
END DO

IF (ALLOCATED(con)) DEALLOCATE (con)

END PROCEDURE FacetTopology_Tetrahedron

!----------------------------------------------------------------------------
!                                                   TotalEntities_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalEntities_Tetrahedron
ans(2:4) = [6, 4, 1]
ans(1) = TotalNodesInElement_Tetrahedron(elemType)
END PROCEDURE TotalEntities_Tetrahedron

!----------------------------------------------------------------------------
!                                            TotalNodesInElement_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalNodesInElement_Tetrahedron
SELECT CASE (elemType)
CASE (TypeTetrahedronNameOpt%Tetrahedron4)
  ans = 4
CASE (TypeTetrahedronNameOpt%Tetrahedron10)
  ans = 10
CASE (TypeTetrahedronNameOpt%Tetrahedron20)
  ans = 20
CASE (TypeTetrahedronNameOpt%Tetrahedron35)
  ans = 35
CASE (TypeTetrahedronNameOpt%Tetrahedron56)
  ans = 56
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Tetrahedron

!----------------------------------------------------------------------------
!                                                   ElementOrder_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Tetrahedron
SELECT CASE (ElemType)
CASE (TypeTetrahedronNameOpt%Tetrahedron4)
  ans = 1
CASE (TypeTetrahedronNameOpt%Tetrahedron10)
  ans = 2
CASE (TypeTetrahedronNameOpt%Tetrahedron20)
  ans = 3
CASE (TypeTetrahedronNameOpt%Tetrahedron35)
  ans = 4
CASE (TypeTetrahedronNameOpt%Tetrahedron56)
  ans = 5
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementOrder_Tetrahedron

!----------------------------------------------------------------------------
!                                                     ElementType_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementType_Tetrahedron
SELECT CASE (elemName)
CASE ("Tetrahedron4", "Tetrahedron")
  ans = TypeTetrahedronNameOpt%Tetrahedron4
CASE ("Tetrahedron10")
  ans = TypeTetrahedronNameOpt%Tetrahedron10
CASE ("Tetrahedron20")
  ans = TypeTetrahedronNameOpt%Tetrahedron20
CASE ("Tetrahedron35")
  ans = TypeTetrahedronNameOpt%Tetrahedron35
CASE ("Tetrahedron56")
  ans = TypeTetrahedronNameOpt%Tetrahedron56
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Tetrahedron

!----------------------------------------------------------------------------
!                                                 FacetElements_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Tetrahedron1
INTEGER(I4B) :: ii, istart, tsize, jj
TYPE(ReferenceTopology_) :: topo

istart = refelem%entityCounts(1) + refelem%entityCounts(2)
! tPoints + tEdges

ii = 1
ans(ii)%nsd = refelem%nsd
ans(ii)%interpolationPointType = refelem%interpolationPointType
ans(ii)%xij = InterpolationPoint_Triangle( &
  & order = refelem%order, &
  & ipType = refelem%interpolationPointType, &
  & layout = "VEFC")

DO ii = 2, 4
  ans(ii)%nsd = ans(1)%nsd
  ans(ii)%interpolationPointType = ans(1)%interpolationPointType
  ans(ii)%xij = ans(1)%xij
END DO

DO ii = 1, 4

  topo = refelem%topology(istart + ii)
  ans(ii)%xidimension = topo%xidimension
  ans(ii)%name = topo%name

  ans(ii)%order = ElementOrder_Triangle(topo%name)
  ans(ii)%entityCounts = TotalEntities_Triangle(topo%name)

  tsize = SUM(ans(ii)%entityCounts)
  ! ALLOCATE (ans(ii)%topology(tsize))
  CALL RefTopoReallocate(ans(ii)%topology, tsize)

  ! points
  DO jj = 1, ans(ii)%entityCounts(1)
    ans(ii)%topology(jj) = ReferenceTopology(nptrs=topo%nptrs(jj:jj), &
      & name = TypePointNameOpt%Point)
  END DO

  ! lines
  jj = ans(ii)%entityCounts(1)
  CALL FacetTopology_Triangle(elemType=topo%name,  &
    & nptrs = topo%nptrs, ans = ans(ii)%topology(jj + 1:))

  ! surface
  tsize = jj + ans(ii)%entityCounts(2)
  ans(ii)%topology(tsize + 1) = ReferenceTopology(nptrs=topo%nptrs, &
    & name = topo%name)

END DO

CALL DEALLOCATE (topo)

END PROCEDURE FacetElements_Tetrahedron1

!----------------------------------------------------------------------------
!                                                 FacetElements_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Tetrahedron2
INTEGER(I4B) :: ii, jj, order, entityCounts(4), tsize
INTEGER(I4B), ALLOCATABLE :: edgeCon(:, :), faceCon(:, :)
INTEGER(I4B) :: faceElemType(4), tFaceNodes(4)

CALL GetFaceElemType_Tetrahedron(faceElemType=faceElemType,  &
  & tFaceNodes = tFaceNodes, elemType = elemType)

entityCounts = TotalEntities_Tetrahedron(elemType)
order = ElementOrder_Tetrahedron(elemType)

CALL Reallocate(edgeCon, order + 1, entityCounts(2))
CALL Reallocate(faceCon, tFaceNodes(1), entityCounts(3))

CALL GetEdgeConnectivity_Tetrahedron(con=edgeCon, order=order)
CALL GetFaceConnectivity_Tetrahedron(con=faceCon, order=order)

DO ii = 1, entityCounts(3)

  ans(ii)%xiDimension = 2
  ans(ii)%order = order
  ans(ii)%name = faceElemType(ii)
  ans(ii)%interpolationPointType = TypeInterpolationOpt%Equidistance

  ans(ii)%xij = InterpolationPoint_Triangle(  &
    & order = ans(ii)%order, &
    & ipType = ans(ii)%interpolationPointType, &
    & layout = "VEFC")

  ans(ii)%nsd = nsd
  ans(ii)%entityCounts = TotalEntities_Triangle(ans(ii)%name)

  tsize = SUM(ans(ii)%entityCounts)
  ! ALLOCATE (ans(ii)%topology(tsize))
  CALL RefTopoReallocate(ans(ii)%topology, tsize)

  ! points
  DO jj = 1, ans(ii)%entityCounts(1)
    ans(ii)%topology(jj) = Referencetopology(nptrs=faceCon(jj:jj, ii),  &
      & name = TypePointNameOpt%Point)
  END DO

  ! lines
  jj = ans(ii)%entityCounts(1)
  CALL FacetTopology_Triangle(elemType=ans(ii)%name,  &
    & nptrs = faceCon(:, ii), ans = ans(ii)%topology(jj + 1:))

  ! surface
  tsize = jj + ans(ii)%entityCounts(2)
  ans(ii)%topology(tsize + 1) = ReferenceTopology(nptrs=faceCon(:, ii), &
    & name = ans(ii)%name)

END DO

IF (ALLOCATED(edgeCon)) DEALLOCATE (edgeCon)
IF (ALLOCATED(faceCon)) DEALLOCATE (faceCon)
END PROCEDURE FacetElements_Tetrahedron2

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate_Ref_Tetrahedron
INTEGER(I4B), PARAMETER :: tNodes = 4, tFaces = 4, tEdges = 6
INTEGER(I4B) :: ii, jj, p1p2(2, tEdges), lloop(3, tFaces)
REAL(DFP) :: unit_xij(3, tNodes), biunit_xij(3, tNodes)

CALL DEALLOCATE (obj)

unit_xij = RefCoord_Tetrahedron("UNIT")
biunit_xij = RefCoord_Tetrahedron("BIUNIT")

IF (PRESENT(xij)) THEN
  obj%xij = xij(1:3, 1:4)

  IF (ALL(obj%xij(1:3, 1:4) .approxeq. unit_xij)) THEN
    obj%domainName = "UNIT"
  ELSE IF (ALL(obj%xij(1:3, 1:4) .approxeq. biunit_xij)) THEN
    obj%domainName = "BIUNIT"
  ELSE
    obj%domainName = "GENERAL"
  END IF

ELSE

  IF (PRESENT(domainName)) THEN
    obj%domainName = UpperCase(domainName)
    IF (obj%domainName .EQ. "UNIT" .OR. obj%domainName .EQ. "BIUNIT") THEN
      obj%xij = RefCoord_Tetrahedron(obj%domainName)
    END IF
  ELSE
    obj%domainName = "UNIT"
    obj%xij = RefCoord_Tetrahedron(obj%domainName)
  END IF

END IF

CALL GetEdgeConnectivity_Tetrahedron(con=p1p2, order=1)
CALL GetFaceConnectivity_Tetrahedron(con=lloop, order=1)

obj%entityCounts = [tNodes, tEdges, tFaces, 1_I4B]
obj%xidimension = 3
obj%name = TypeTetrahedronNameOpt%Tetrahedron4
obj%order = 1_I4B
obj%nsd = nsd

ii = SUM(obj%entityCounts)
CALL RefTopoReallocate(obj%topology, ii)

! points
DO ii = 1, obj%entityCounts(1)
  obj%topology(ii) = ReferenceTopology([ii], TypePointNameOpt%Point)
END DO

! lines
jj = obj%entityCounts(1)
DO ii = 1, obj%entityCounts(2)
  obj%topology(jj + ii) = ReferenceTopology(p1p2(:, ii), &
                                            TypeLineNameOpt%Line2)
END DO

! faces
jj = jj + obj%entityCounts(2)
DO ii = 1, obj%entityCounts(3)
  obj%topology(jj + ii) = ReferenceTopology(lloop(:, ii), &
                                            TypeTriangleNameOpt%Triangle3)
END DO

! cell
jj = jj + obj%entityCounts(3)
obj%topology(jj + 1) = ReferenceTopology(arange(1_I4B, tNodes), &
                                         TypeTetrahedronNameOpt%Tetrahedron4)

obj%highorderElement => HighOrderElement_Tetrahedron
END PROCEDURE Initiate_Ref_Tetrahedron

!----------------------------------------------------------------------------
!                                                      ReferenceTetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Tetrahedron
CALL Initiate_Ref_Tetrahedron(obj=obj, nsd=nsd, xij=xij,  &
  & domainName = domainName)
END PROCEDURE Reference_Tetrahedron

!----------------------------------------------------------------------------
!                                              ReferenceTetrahedron_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Tetrahedron_Pointer
ALLOCATE (obj)
CALL Initiate_Ref_Tetrahedron(obj=obj, nsd=nsd, xij=xij,  &
  & domainName = domainName)
END PROCEDURE Reference_Tetrahedron_Pointer

!----------------------------------------------------------------------------
!                                                             LagrangeElement
!----------------------------------------------------------------------------

MODULE PROCEDURE HighOrderElement_Tetrahedron
INTEGER(I4B), PARAMETER :: tNodes = 4
INTEGER(I4B) :: ii, tFaceNodes(4), faceElemType(4), jj,  &
  & edgetype
INTEGER(I4B), ALLOCATABLE :: edgecon(:, :), facecon(:, :)

CALL DEALLOCATE (obj)

obj%xij = InterpolationPoint_Tetrahedron( &
  & xij = refelem%xij(1:3, 1:tNodes), &
  & order = order, &
  & ipType = ipType, &
  & layout = "VEFC")

obj%domainName = refelem%domainName
obj%nsd = refelem%nsd
obj%highOrderElement => refelem%highOrderElement
obj%order = order
obj%interpolationPointType = ipType
obj%xiDimension = refelem%xiDimension

ii = LagrangeDOF_Tetrahedron(order=order)
obj%name = ElementType_Tetrahedron("Tetrahedron"//INT2STR(ii))
obj%entityCounts = TotalEntities_Tetrahedron(obj%name)

ii = SUM(obj%entityCounts)
CALL RefTopoReallocate(obj%topology, ii)

! points
DO ii = 1, obj%entityCounts(1)
  obj%topology(ii) = ReferenceTopology([ii], TypePointNameOpt%Point)
END DO

CALL Reallocate(edgecon, order + 1, obj%entityCounts(2))
CALL GetEdgeConnectivity_Tetrahedron(con=edgecon, order=order)
edgetype = ElementType_Line("Line"//Int2STR(order + 1))

! lines
jj = obj%entityCounts(1)
DO ii = 1, obj%entityCounts(2)
  obj%topology(jj + ii) = ReferenceTopology(nptrs=edgecon(:, ii),  &
    & name = edgetype)
END DO

CALL GetFaceElemType_Tetrahedron(faceElemType=faceElemType,  &
  & tFaceNodes = tFaceNodes, elemType = obj%name)
CALL Reallocate(facecon, tFaceNodes(1), obj%entityCounts(3))
CALL GetFaceConnectivity_Tetrahedron(con=facecon, order=order)

! faces
jj = jj + obj%entityCounts(2)
DO ii = 1, obj%entityCounts(3)
  obj%topology(jj + ii) = ReferenceTopology( &
    & nptrs = facecon(1:tFaceNodes(ii), ii),  &
    & name = faceElemType(ii))
END DO

! cell
jj = jj + obj%entityCounts(3)
obj%topology(jj + 1) = ReferenceTopology( &
  & arange(1_I4B, obj%entityCounts(1)), obj%name)

IF (ALLOCATED(edgecon)) DEALLOCATE (edgecon)
IF (ALLOCATED(facecon)) DEALLOCATE (facecon)

END PROCEDURE HighOrderElement_Tetrahedron

!----------------------------------------------------------------------------
!                                                              MeasureSimplex
!----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Tetrahedron
CALL Volume3D_Tetrahedron(XiJ(1:3, 1:4), ans)
END PROCEDURE Measure_Simplex_Tetrahedron

!----------------------------------------------------------------------------
!                                                         Quality_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Quality_Tetrahedron
INTEGER(I4B), PARAMETER :: edges(4, 6) = RESHAPE( &
                           [1, 2, 3, 4, 1, 3, 2, 4, 1, 4, 2, 3, &
                            2, 3, 1, 4, 2, 4, 1, 3, 3, 4, 1, 2], [4, 6])
!! rows 1 and 2: vertices of the edge; rows 3 and 4: other two vertices
REAL(DFP), PARAMETER :: regularAngle = ACOS(1.0_DFP / 3.0_DFP)
!! dihedral angle of a regular tetrahedron

INTEGER(I4B) :: ii
REAL(DFP) :: x(3, 4), a(3), b(3), c(3), n1(3), n2(3)
REAL(DFP) :: elen(6), ang(6), detJ, vol, surf, denom

ans = 0.0_DFP
x = xij(1:3, 1:4)

! Edge lengths, and dihedral angles between the two faces at each edge.
! ATAN2 stays accurate for angles close to 0 and pi.
DO ii = 1, 6
  a = x(:, edges(2, ii)) - x(:, edges(1, ii))
  n1 = VectorProduct(a, x(:, edges(3, ii)) - x(:, edges(1, ii)))
  n2 = VectorProduct(a, x(:, edges(4, ii)) - x(:, edges(1, ii)))
  elen(ii) = NORM2(a)
  ang(ii) = 0.0_DFP
  IF (NORM2(n1) .GT. 0.0_DFP .AND. NORM2(n2) .GT. 0.0_DFP) THEN
    ang(ii) = ATAN2(NORM2(VectorProduct(n1, n2)), DOT_PRODUCT(n1, n2))
  END IF
END DO

a = x(:, 2) - x(:, 1)
b = x(:, 3) - x(:, 1)
c = x(:, 4) - x(:, 1)
detJ = DOT_PRODUCT(a, VectorProduct(b, c))
vol = ABS(detJ) / 6.0_DFP
surf = 0.5_DFP * (NORM2(VectorProduct(a, b)) &
                  + NORM2(VectorProduct(a, c)) &
                  + NORM2(VectorProduct(b, c)) &
                  + NORM2(VectorProduct(b - a, c - a)))

SELECT CASE (measure)
CASE (QualityMeasure%area)
  ans = Measure_Simplex_Tetrahedron(refelem, xij)

CASE (QualityMeasure%maxAngle)
  ans = MAXVAL(ang)

CASE (QualityMeasure%minAngle)
  ans = MINVAL(ang)

CASE (QualityMeasure%AngleRatio)
  ans = MINVAL(ang) / regularAngle

CASE (QualityMeasure%RadiusRatio)
  ! inradius = 3 * vol / surf, circumradius = NORM2(n1) / (12 * vol)
  n1 = DOT_PRODUCT(a, a) * VectorProduct(b, c) &
       + DOT_PRODUCT(b, b) * VectorProduct(c, a) &
       + DOT_PRODUCT(c, c) * VectorProduct(a, b)
  denom = surf * NORM2(n1)
  IF (denom .GT. 0.0_DFP) ans = 108.0_DFP * vol * vol / denom

CASE (QualityMeasure%EdgeRatio)
  IF (MAXVAL(elen) .GT. 0.0_DFP) ans = MINVAL(elen) / MAXVAL(elen)

CASE (QualityMeasure%AspectRatio)
  IF (vol .GT. 0.0_DFP) THEN
    ans = MAXVAL(elen) * surf / (6.0_DFP * SQRT(6.0_DFP) * vol)
  ELSE
    ans = HUGE(ans)
  END IF

CASE (QualityMeasure%ScaledJacobian)
  ! product of the three edge lengths at each vertex
  denom = MAX(elen(1) * elen(2) * elen(3), &
              elen(1) * elen(4) * elen(5), &
              elen(2) * elen(4) * elen(6), &
              elen(3) * elen(5) * elen(6))
  IF (denom .GT. 0.0_DFP) ans = SQRT(2.0_DFP) * detJ / denom

CASE DEFAULT
  ans = 0.0_DFP

END SELECT

END PROCEDURE Quality_Tetrahedron

!----------------------------------------------------------------------------
!                                                        Volume3D_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Volume3D_Tetrahedron
REAL(DFP) :: a(4, 4)
a(1:3, 1:4) = xij(1:3, 1:4)
a(4, 1:4) = 1.0_DFP
ans = ABS(Det(a)) / 6.0_DFP
END PROCEDURE Volume3D_Tetrahedron

!----------------------------------------------------------------------------
!                                                  Contains_Point_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains_Point_Tetrahedron
REAL(DFP), PARAMETER :: tol = SQRT(EPSILON(1.0_DFP))
REAL(DFP), PARAMETER :: zero = 10.0_DFP * EPSILON(1.0_DFP)
!! a smaller relative volume is only rounding error
REAL(DFP) :: e1(3), e2(3), e3(3), r(3), c23(3), xi(4), vol

e1 = xij(1:3, 2) - xij(1:3, 1)
e2 = xij(1:3, 3) - xij(1:3, 1)
e3 = xij(1:3, 4) - xij(1:3, 1)
r = x(1:3) - xij(1:3, 1)

! six times the signed volume
c23 = VectorProduct(e2, e3)
vol = DOT_PRODUCT(e1, c23)

ans = .FALSE.
IF (ABS(vol) .GT. zero * NORM2(e1) * NORM2(e2) * NORM2(e3)) THEN
  xi(2) = DOT_PRODUCT(r, c23) / vol
  xi(3) = DOT_PRODUCT(r, VectorProduct(e3, e1)) / vol
  xi(4) = DOT_PRODUCT(r, VectorProduct(e1, e2)) / vol
  xi(1) = 1.0_DFP - xi(2) - xi(3) - xi(4)
  ans = ALL(xi .GE. -tol)
END IF
END PROCEDURE Contains_Point_Tetrahedron

!----------------------------------------------------------------------------
!                                                      RefCoord_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE RefCoord_Tetrahedron
CHARACTER(1) :: layout

layout = refTetrahedron(1:1)

SELECT CASE (layout)
CASE ("B", "b")
  ans(1:3, 1) = [-1.0_DFP, -1.0_DFP, -1.0_DFP]
  ans(1:3, 2) = [1.0_DFP, -1.0_DFP, -1.0_DFP]
  ans(1:3, 3) = [-1.0_DFP, 1.0_DFP, -1.0_DFP]
  ans(1:3, 4) = [-1.0_DFP, -1.0_DFP, 1.0_DFP]

CASE ("U", "u")
  ans(1:3, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  ans(1:3, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  ans(1:3, 3) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
  ans(1:3, 4) = [0.0_DFP, 0.0_DFP, 1.0_DFP]

END SELECT
END PROCEDURE RefCoord_Tetrahedron

!----------------------------------------------------------------------------
!                                           GetEdgeConnectivity_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeConnectivity_Tetrahedron
INTEGER(I4B) :: order0, ii, jj, iface
con(1:2, 1) = [1, 2]
con(1:2, 2) = [1, 3]
con(1:2, 3) = [1, 4]
con(1:2, 4) = [2, 3]
con(1:2, 5) = [2, 4]
con(1:2, 6) = [3, 4]

order0 = Input(default=1_I4B, option=order)

IF (PRESENT(ncol)) ncol = 6
IF (PRESENT(nrow)) nrow = order0 + 1

jj = 4
DO iface = 1, 6
  DO ii = 1, order0 - 1
    con(2 + ii, iface) = jj + ii
  END DO
  jj = jj + order0 - 1
END DO

END PROCEDURE GetEdgeConnectivity_Tetrahedron

!----------------------------------------------------------------------------
!                                           GetFaceConnectivity_Tetrahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Tetrahedron
INTEGER(I4B), PARAMETER :: faceVert(3, 4) = RESHAPE( &
                           [1, 3, 2, 1, 2, 4, 1, 4, 3, 2, 3, 4], [3, 4])
!! vertices of each face
INTEGER(I4B), PARAMETER :: edgeId(4, 4) = RESHAPE( &
                           [0, 1, 2, 3, 1, 0, 4, 5, 2, 4, 0, 6, 3, 5, 6, &
                            0], [4, 4])
!! edge number from its two vertices
!! IJK2VEFC_Tetrahedron numbers the interior nodes of each face as a
!! triangle with the vertices of faceVert, so they are taken in order

INTEGER(I4B) :: order0, ii, jj, kk, iface, cnt, istart, p, v1, v2, tedge
LOGICAL(LGT) :: isforward

order0 = Input(default=1_I4B, option=order)
tedge = MAX(order0 - 1_I4B, 0_I4B)

DO iface = 1, 4

  ! vertices
  con(1:3, iface) = faceVert(1:3, iface)
  cnt = 3

  ! nodes on the edges; an edge runs from its lower to its higher vertex
  DO jj = 1, 3
    v1 = faceVert(jj, iface)
    v2 = faceVert(MOD(jj, 3) + 1, iface)
    isforward = v1 .LT. v2
    istart = 4 + (edgeId(v1, v2) - 1) * tedge
    DO ii = 1, tedge
      con(cnt + ii, iface) = istart + MERGE(ii, tedge + 1 - ii, isforward)
    END DO
    cnt = cnt + tedge
  END DO

  ! nodes inside the face: nested triangles of order p
  istart = 4 + 6 * tedge + (iface - 1) * (tedge * (tedge - 1) / 2)
  p = order0 - 3
  DO WHILE (p .GT. 0)
    ! three corners, then the nodes on the edges of the ring
    kk = 3 + 3 * (p - 1)
    DO ii = 1, kk
      con(cnt + ii, iface) = istart + ii
    END DO
    cnt = cnt + kk
    istart = istart + kk
    p = p - 3
  END DO

  ! node at the center of the face
  IF (p .EQ. 0) THEN
    cnt = cnt + 1
    con(cnt, iface) = istart + 1
  END IF

END DO

IF (PRESENT(nrow)) nrow = cnt
IF (PRESENT(ncol)) ncol = 4

END PROCEDURE GetFaceConnectivity_Tetrahedron

!----------------------------------------------------------------------------
!                                                            GetFaceElemType
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Tetrahedron1
INTEGER(I4B) :: elemType0
elemType0 = Input(default=TypeTetrahedronNameOpt%Tetrahedron4, &
                  option=elemType)

SELECT CASE (elemType0)
CASE (TypeTetrahedronNameOpt%Tetrahedron4)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:4) = TypeTriangleNameOpt%Triangle3

  IF (PRESENT(tFaceNodes)) tFaceNodes(1:4) = 3_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron10)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:4) = TypeTriangleNameOpt%Triangle6

  IF (PRESENT(tFaceNodes)) tFaceNodes(1:4) = 6_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron20)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:4) = TypeTriangleNameOpt%Triangle10

  IF (PRESENT(tFaceNodes)) tFaceNodes(1:4) = 10_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron35)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:4) = TypeTriangleNameOpt%Triangle15

  IF (PRESENT(tFaceNodes)) tFaceNodes(1:4) = 15_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron56)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:4) = TypeTriangleNameOpt%Triangle21

  IF (PRESENT(tFaceNodes)) tFaceNodes(1:4) = 21_I4B

END SELECT
END PROCEDURE GetFaceElemType_Tetrahedron1

!----------------------------------------------------------------------------
!                                                            GetFaceElemType
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Tetrahedron2
SELECT CASE (elemType)
CASE (TypeTetrahedronNameOpt%Tetrahedron4)
  faceElemType = TypeTriangleNameOpt%Triangle3
  tFaceNodes = 3_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron10)
  faceElemType = TypeTriangleNameOpt%Triangle6
  tFaceNodes = 6_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron20)
  faceElemType = TypeTriangleNameOpt%Triangle10
  tFaceNodes = 10_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron35)
  faceElemType = TypeTriangleNameOpt%Triangle15
  tFaceNodes = 15_I4B

CASE (TypeTetrahedronNameOpt%Tetrahedron56)
  faceElemType = TypeTriangleNameOpt%Triangle21
  tFaceNodes = 21_I4B

END SELECT
END PROCEDURE GetFaceElemType_Tetrahedron2

END SUBMODULE Methods
