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
! summary: This module contains method for [[ReferenceHexahedron_]]

SUBMODULE(ReferenceHexahedron_Method) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE ArangeUtility, ONLY: Arange
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: TypeHexahedronNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: TypeLineNameOpt
USE BaseType, ONLY: TypePointNameOpt
USE BaseType, ONLY: TypeQuadrangleNameOpt
USE HexahedronInterpolationUtility, ONLY: IJK2VEFC_Hexahedron
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron
USE HexahedronInterpolationUtility, ONLY: LagrangeDOF_Hexahedron
USE InputUtility, ONLY: Input
USE MiscUtility, ONLY: Int2Str
USE ProductUtility, ONLY: VectorProduct
USE QuadrangleInterpolationUtility, ONLY: IJ2VEFC_Quadrangle_AntiClockwise
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceElement_Method, ONLY: RefTopoReallocate
USE ReferenceLine_Method, ONLY: ElementType_Line
USE ReferencePrism_Method, ONLY: PolyhedronVolume3D
USE ReferenceQuadrangle_Method, ONLY: ElementOrder_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: FacetTopology_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: RefCoord_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: TotalEntities_Quadrangle
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                   ElementName_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Hexahedron
SELECT CASE (elemType)
CASE (TypeHexahedronNameOpt%Hexahedron8)
  ans = "Hexahedron8"

CASE (TypeHexahedronNameOpt%Hexahedron27)
  ans = "Hexahedron27"

CASE (TypeHexahedronNameOpt%Hexahedron20)
  ans = "Hexahedron20"

CASE (TypeHexahedronNameOpt%Hexahedron64)
  ans = "Hexahedron64"

CASE (TypeHexahedronNameOpt%Hexahedron125)
  ans = "Hexahedron125"

CASE DEFAULT
  ans = "NONE"
END SELECT

END PROCEDURE ElementName_Hexahedron

!----------------------------------------------------------------------------
!                                                   FacetElements_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Hexahedron1
INTEGER(I4B), PARAMETER :: tface = 6
INTEGER(I4B) :: ii, istart, tsize, jj
TYPE(ReferenceTopology_) :: topo

istart = refelem%entityCounts(1) + refelem%entityCounts(2)
! tPoints + tEdges

ii = 1
ans(ii)%nsd = refelem%nsd
ans(ii)%interpolationPointType = refelem%interpolationPointType
ans(ii)%xij = InterpolationPoint_Quadrangle( &
  & order=refelem%order, &
  & ipType=refelem%interpolationPointType, &
  & layout="VEFC")

DO ii = 2, tface
  ans(ii)%nsd = ans(1)%nsd
  ans(ii)%interpolationPointType = ans(1)%interpolationPointType
  ans(ii)%xij = ans(1)%xij
END DO

DO ii = 1, tface

  topo = refelem%topology(istart + ii)
  ans(ii)%xidimension = topo%xidimension
  ans(ii)%name = topo%name

  ans(ii)%order = ElementOrder_Quadrangle(topo%name)
  ans(ii)%entityCounts = TotalEntities_Quadrangle(topo%name)

  tsize = SUM(ans(ii)%entityCounts)
  ! ALLOCATE (ans(ii)%topology(tsize))
  CALL RefTopoReallocate(ans(ii)%topology, tsize)

  ! points
  DO jj = 1, ans(ii)%entityCounts(1)
    ans(ii)%topology(jj) = ReferenceTopology(nptrs=topo%nptrs(jj:jj), &
      & name=TypePointNameOpt%Point)
  END DO

  ! lines
  jj = ans(ii)%entityCounts(1)
  CALL FacetTopology_Quadrangle(elemType=topo%name,  &
    & nptrs=topo%nptrs, ans=ans(ii)%topology(jj + 1:))

  ! surface
  tsize = jj + ans(ii)%entityCounts(2)
  ans(ii)%topology(tsize + 1) = ReferenceTopology(nptrs=topo%nptrs, &
    & name=topo%name)

END DO

CALL DEALLOCATE (topo)

END PROCEDURE FacetElements_Hexahedron1

!----------------------------------------------------------------------------
!                                                   FacetElements_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Hexahedron2
INTEGER(I4B), PARAMETER :: tface = 6
INTEGER(I4B) :: ii, jj, order, entityCounts(4), tsize
INTEGER(I4B), ALLOCATABLE :: edgeCon(:, :), faceCon(:, :)
INTEGER(I4B) :: faceElemType(tface), tFaceNodes(tface)
REAL(DFP), ALLOCATABLE :: xij(:, :)

CALL GetFaceElemType_Hexahedron( &
  & faceElemType=faceElemType, &
  & tFaceNodes=tFaceNodes, &
  & elemType=elemType)

entityCounts = TotalEntities_Hexahedron(elemType)
order = ElementOrder_Hexahedron(elemType)

CALL Reallocate(edgeCon, order + 1, entityCounts(2))
! GetFaceConnectivity_Hexahedron always writes 4 rows
CALL Reallocate(faceCon, MAX(tFaceNodes(1), 4_I4B), tface)

CALL GetEdgeConnectivity_Hexahedron(con=edgeCon, order=order)
CALL GetFaceConnectivity_Hexahedron(con=faceCon, order=order, &
                                    elemType=elemType)

DO ii = 1, tface

  ans(ii)%xiDimension = 2
  ans(ii)%order = order
  ans(ii)%name = faceElemType(ii)
  ans(ii)%interpolationPointType = TypeInterpolationOpt%Equidistance

  ans(ii)%nsd = nsd
  ans(ii)%entityCounts = TotalEntities_Quadrangle(ans(ii)%name)

  ! The face of Hexahedron20 has no centre point, which is the last one
  xij = InterpolationPoint_Quadrangle( &
        order=ans(ii)%order, &
        ipType=ans(ii)%interpolationPointType, &
        layout="VEFC")
  ans(ii)%xij = xij(:, 1:ans(ii)%entityCounts(1))

  tsize = SUM(ans(ii)%entityCounts)
  CALL RefTopoReallocate(ans(ii)%topology, tsize)
  ! ALLOCATE (ans(ii)%topology(tsize))

  ! points
  DO jj = 1, ans(ii)%entityCounts(1)
    ans(ii)%topology(jj) = Referencetopology(nptrs=faceCon(jj:jj, ii),  &
      & name=TypePointNameOpt%Point)
  END DO

  ! lines
  jj = ans(ii)%entityCounts(1)
  CALL FacetTopology_Quadrangle(elemType=ans(ii)%name,  &
    & nptrs=faceCon(:, ii), ans=ans(ii)%topology(jj + 1:))

  ! surface
  tsize = jj + ans(ii)%entityCounts(2)
  ans(ii)%topology(tsize + 1) = ReferenceTopology(nptrs=faceCon(:, ii), &
    & name=ans(ii)%name)

END DO

IF (ALLOCATED(edgeCon)) DEALLOCATE (edgeCon)
IF (ALLOCATED(faceCon)) DEALLOCATE (faceCon)
END PROCEDURE FacetElements_Hexahedron2

!----------------------------------------------------------------------------
!                                                 FacetTopology_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetTopology_Hexahedron
INTEGER(I4B), PARAMETER :: tface = 6
INTEGER(I4B) :: ii, faceElemType(tface), tFaceNodes(tface)
INTEGER(I4B), ALLOCATABLE :: con(:, :)

CALL GetFaceElemType_Hexahedron(faceElemType=faceElemType,  &
  & elemType=elemType, tFaceNodes=tFaceNodes)

! GetFaceConnectivity_Hexahedron always writes 4 rows
CALL Reallocate(con, MAX(tFaceNodes(1), 4_I4B), tface)

ii = ElementOrder_Hexahedron(elemType=elemType)
CALL GetFaceConnectivity_Hexahedron(con=con, order=ii, elemType=elemType)

DO ii = 1, tface
  ans(ii)%nptrs = nptrs(con(1:tFaceNodes(ii), ii))
  ans(ii)%xiDimension = 2
  ans(ii)%name = faceElemType(ii)
END DO

IF (ALLOCATED(con)) DEALLOCATE (con)
END PROCEDURE FacetTopology_Hexahedron

!----------------------------------------------------------------------------
!                                                  TotalEntities_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalEntities_Hexahedron
ans(2:4) = [12, 6, 1]
ans(1) = TotalNodesInElement_Hexahedron(elemType)
END PROCEDURE TotalEntities_Hexahedron

!----------------------------------------------------------------------------
!                                            TotalNodesInElement_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalNodesInElement_Hexahedron
SELECT CASE (elemType)
CASE (TypeHexahedronNameOpt%Hexahedron8)
  ans = 8
CASE (TypeHexahedronNameOpt%Hexahedron20)
  ans = 20
CASE (TypeHexahedronNameOpt%Hexahedron27)
  ans = 27
CASE (TypeHexahedronNameOpt%Hexahedron64)
  ans = 64
CASE (TypeHexahedronNameOpt%Hexahedron125)
  ans = 125
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Hexahedron

!----------------------------------------------------------------------------
!                                                     ElementType_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementType_Hexahedron
SELECT CASE (elemName)
CASE ("Hexahedron8", "Hexahedron")
  ans = TypeHexahedronNameOpt%Hexahedron8
CASE ("Hexahedron20")
  ans = TypeHexahedronNameOpt%Hexahedron20
CASE ("Hexahedron27")
  ans = TypeHexahedronNameOpt%Hexahedron27
CASE ("Hexahedron64")
  ans = TypeHexahedronNameOpt%Hexahedron64
CASE ("Hexahedron125")
  ans = TypeHexahedronNameOpt%Hexahedron125
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Hexahedron

!----------------------------------------------------------------------------
!                                                 ElementOrder_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Hexahedron
SELECT CASE (ElemType)
CASE (TypeHexahedronNameOpt%Hexahedron)
  ans = 1
CASE (TypeHexahedronNameOpt%Hexahedron20)
  ans = 2
CASE (TypeHexahedronNameOpt%Hexahedron27)
  ans = 2
CASE (TypeHexahedronNameOpt%Hexahedron64)
  ans = 3
CASE (TypeHexahedronNameOpt%Hexahedron125)
  ans = 4
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementOrder_Hexahedron

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate_Ref_Hexahedron
INTEGER(I4B) :: ii, jj
INTEGER(I4B) :: p1p2(2, 12), lloop(4, 6), vol(8, 1)
REAL(DFP) :: unit_xij(3, 8), biunit_xij(3, 8)

CALL DEALLOCATE (obj)
unit_xij = RefCoord_Hexahedron("UNIT")
biunit_xij = RefCoord_Hexahedron("BIUNIT")

IF (PRESENT(xij)) THEN
  obj%xij = xij(1:3, 1:8)
  IF (ALL(obj%xij(1:3, 1:8) .approxeq.unit_xij)) THEN
    obj%domainName = "UNIT"
  ELSE IF (ALL(obj%xij(1:3, 1:8) .approxeq.biunit_xij)) THEN
    obj%domainName = "BIUNIT"
  ELSE
    obj%domainName = "GENERAL"
  END IF

ELSE

  IF (PRESENT(domainName)) THEN
    obj%domainName = UpperCase(domainName)
    IF (obj%domainName .EQ. "UNIT" .OR. obj%domainName .EQ. "BIUNIT") THEN
      obj%xij = RefCoord_Hexahedron(obj%domainName)
    END IF
  ELSE
    obj%domainName = "BIUNIT"
    obj%xij = RefCoord_Hexahedron(obj%domainName)
  END IF

END IF

CALL GetEdgeConnectivity_Hexahedron(con=p1p2, order=1_I4B)
CALL GetFaceConnectivity_Hexahedron(con=lloop, order=1_I4B)

vol(:, 1) = arange(1_I4B, 8_I4B)

obj%entityCounts = TotalEntities_Hexahedron(TypeHexahedronNameOpt%Hexahedron8)
obj%xidimension = 3
obj%name = TypeHexahedronNameOpt%Hexahedron8
obj%order = 1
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
  obj%topology(jj + ii) = ReferenceTopology(nptrs=p1p2(:, ii),  &
    & name=TypeLineNameOpt%Line2)
END DO

! faces
jj = jj + obj%entityCounts(2)
DO ii = 1, obj%entityCounts(3)
  obj%topology(jj + ii) = ReferenceTopology(nptrs=lloop(:, ii),  &
  & name=TypeQuadrangleNameOpt%Quadrangle4)
END DO

! cell
jj = jj + obj%entityCounts(3)
obj%topology(jj + 1) = ReferenceTopology( &
                       vol(:, 1), TypeHexahedronNameOpt%Hexahedron8)

obj%highorderElement => HighOrderElement_Hexahedron
END PROCEDURE Initiate_Ref_Hexahedron

!----------------------------------------------------------------------------
!                                                       ReferenceHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Hexahedron
CALL Initiate_Ref_Hexahedron(obj=obj, nsd=NSD, xij=xij,  &
  & domainName=domainName)
END PROCEDURE Reference_Hexahedron

!----------------------------------------------------------------------------
!                                                        ReferenceHexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Hexahedron_Pointer
ALLOCATE (obj)
CALL Initiate_Ref_Hexahedron(obj=obj, nsd=NSD, xij=xij,  &
  & domainName=domainName)
END PROCEDURE Reference_Hexahedron_Pointer

!----------------------------------------------------------------------------
!                                                          highOrderElement
!----------------------------------------------------------------------------

MODULE PROCEDURE HighOrderElement_Hexahedron
INTEGER(I4B) :: ii, tFaceNodes(6), faceElemType(6), jj,  &
  & edgetype
INTEGER(I4B), ALLOCATABLE :: edgecon(:, :), facecon(:, :)

CALL DEALLOCATE (obj)

obj%xij = InterpolationPoint_Hexahedron( &
  & xij=refelem%xij(1:3, 1:8), &
  & order=order, &
  & ipType=ipType, &
  & layout="VEFC")

obj%domainName = refelem%domainName
obj%nsd = refelem%nsd
obj%highOrderElement => refelem%highOrderElement
obj%order = order
obj%xiDimension = refelem%xiDimension
obj%interpolationPointType = ipType

ii = LagrangeDOF_Hexahedron(order=order)
obj%name = ElementType_Hexahedron("Hexahedron"//INT2STR(ii))
obj%entityCounts = TotalEntities_Hexahedron(obj%name)

ii = SUM(obj%entityCounts)
CALL RefTopoReallocate(obj%topology, ii)

! points
DO ii = 1, obj%entityCounts(1)
  obj%topology(ii) = ReferenceTopology([ii], TypePointNameOpt%Point)
END DO

CALL Reallocate(edgecon, order + 1, obj%entityCounts(2))
CALL GetEdgeConnectivity_Hexahedron(con=edgecon, order=order)
edgetype = ElementType_Line("Line"//Int2STR(order + 1))

! lines
jj = obj%entityCounts(1)
DO ii = 1, obj%entityCounts(2)
  obj%topology(jj + ii) = ReferenceTopology(nptrs=edgecon(:, ii),  &
    & name=edgetype)
END DO

CALL GetFaceElemType_Hexahedron(faceElemType=faceElemType,  &
  & tFaceNodes=tFaceNodes, elemType=obj%name)
! GetFaceConnectivity_Hexahedron always writes 4 rows
CALL Reallocate(facecon, MAX(tFaceNodes(1), 4_I4B), obj%entityCounts(3))
CALL GetFaceConnectivity_Hexahedron(con=facecon, order=order, &
                                    elemType=obj%name)

! faces
jj = jj + obj%entityCounts(2)
DO ii = 1, obj%entityCounts(3)
  obj%topology(jj + ii) = ReferenceTopology( &
    & nptrs=facecon(1:tFaceNodes(ii), ii),  &
    & name=faceElemType(ii))
END DO

! cell
jj = jj + obj%entityCounts(3)
obj%topology(jj + 1) = ReferenceTopology( &
  & arange(1_I4B, obj%entityCounts(1)), obj%name)

IF (ALLOCATED(edgecon)) DEALLOCATE (edgecon)
IF (ALLOCATED(facecon)) DEALLOCATE (facecon)

END PROCEDURE HighOrderElement_Hexahedron

!----------------------------------------------------------------------------
!                                                              MeasureSimplex
!----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Hexahedron
CALL Volume3D_Hexahedron(xij=xij, ans=ans)
END PROCEDURE Measure_Simplex_Hexahedron

!----------------------------------------------------------------------------
!                                                          Quality_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Quality_Hexahedron
INTEGER(I4B), PARAMETER :: corners(3, 8) = RESHAPE( &
                           [2, 4, 5, 3, 1, 6, 4, 2, 7, 1, 3, 8, &
                            8, 6, 1, 5, 7, 2, 6, 8, 3, 7, 5, 4], [3, 8])
!! vertices next to each vertex; the order gives a positive Jacobian
INTEGER(I4B), PARAMETER :: edges(2, 12) = RESHAPE( &
                           [1, 2, 2, 3, 3, 4, 4, 1, 5, 6, 6, 7, &
                            7, 8, 8, 5, 1, 5, 2, 6, 3, 7, 4, 8], [2, 12])
!! vertices of each edge
INTEGER(I4B), PARAMETER :: diagonals(4, 6) = RESHAPE( &
                           [1, 3, 2, 4, 5, 7, 6, 8, 1, 6, 2, 5, &
                            2, 7, 3, 6, 3, 8, 4, 7, 4, 5, 1, 8], [4, 6])
!! vertices of the two diagonals of each face
REAL(DFP), PARAMETER :: rightAngle = ACOS(0.0_DFP)
!! dihedral angle of a cube

INTEGER(I4B) :: ii
REAL(DFP) :: x(3, 8), a(3), b(3), c(3), ab(3), bc(3), ca(3)
REAL(DFP) :: elen(12), ang(3, 8), sj(8), vol, surf, denom

ans = 0.0_DFP
x = xij(1:3, 1:8)

DO ii = 1, 12
  elen(ii) = NORM2(x(:, edges(2, ii)) - x(:, edges(1, ii)))
END DO

! The three edges at a vertex span three planes. A face can be warped, so
! each vertex has its own dihedral angles.
DO ii = 1, 8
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
  ans = Measure_Simplex_Hexahedron(refelem, xij)

CASE (QualityMeasure%maxAngle)
  ans = MAXVAL(ang)

CASE (QualityMeasure%minAngle)
  ans = MINVAL(ang)

CASE (QualityMeasure%AngleRatio)
  ans = MINVAL(ang) / rightAngle

CASE (QualityMeasure%EdgeRatio)
  IF (MAXVAL(elen) .GT. 0.0_DFP) ans = MINVAL(elen) / MAXVAL(elen)

CASE (QualityMeasure%AspectRatio)
  vol = ABS(Measure_Simplex_Hexahedron(refelem, xij))
  surf = 0.0_DFP
  DO ii = 1, 6
    ! area of a face: half the cross product of its diagonals
    a = x(:, diagonals(2, ii)) - x(:, diagonals(1, ii))
    b = x(:, diagonals(4, ii)) - x(:, diagonals(3, ii))
    surf = surf + 0.5_DFP * NORM2(VectorProduct(a, b))
  END DO

  IF (vol .GT. 0.0_DFP) THEN
    ans = MAXVAL(elen) * surf / (6.0_DFP * vol)
  ELSE
    ans = HUGE(ans)
  END IF

CASE (QualityMeasure%ScaledJacobian)
  ans = MINVAL(sj)

CASE DEFAULT
  ! RadiusRatio and unknown measures are not defined for a hexahedron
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

END PROCEDURE Quality_Hexahedron

!----------------------------------------------------------------------------
!                                                       Volume3D_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Volume3D_Hexahedron
INTEGER(I4B), PARAMETER :: tface = 6, tvert = 4
INTEGER(I4B), PARAMETER :: order(tface) = tvert
INTEGER(I4B) :: con(tvert, tface)

! Only the four vertices of each face matter for the volume
CALL GetFaceConnectivity_Hexahedron(con=con, order=1_I4B)
CALL PolyhedronVolume3D(coord=xij(1:3, 1:8), order_max=tvert, &
                        face_num=tface, node=TRANSPOSE(con), &
                        node_num=8_I4B, order=order, ans=ans)
END PROCEDURE Volume3D_Hexahedron

!----------------------------------------------------------------------------
!                                                   Contains_Point_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains_Point_Hexahedron
REAL(DFP), PARAMETER :: tol = SQRT(EPSILON(1.0_DFP))
REAL(DFP), PARAMETER :: zero = 10.0_DFP * EPSILON(1.0_DFP)
!! a smaller relative volume is only rounding error
REAL(DFP) :: vert(3, 8), biunit(3, 8), low(3), high(3), length, y(3), &
             jac(3, 3), vol
INTEGER(I4B) :: ii

ans = .FALSE.
vert = xij(1:3, 1:8)

low = MINVAL(vert, dim=2)
high = MAXVAL(vert, dim=2)
length = MAXVAL(high - low)

IF (ANY(x(1:3) .LT. low - tol * length)) RETURN
IF (ANY(x(1:3) .GT. high + tol * length)) RETURN

biunit = RefCoord_Hexahedron("BIUNIT")

! Jacobian at the centre
CALL Map(xi=[0.0_DFP, 0.0_DFP, 0.0_DFP], y=y, jac=jac)
vol = DOT_PRODUCT(jac(:, 1), VectorProduct(jac(:, 2), jac(:, 3)))
IF (ABS(vol) .LE. zero * length**3) RETURN

ans = Search([0.0_DFP, 0.0_DFP, 0.0_DFP])
IF (ans) RETURN

! second start, on the side of the nearest vertex
ii = MINLOC(SUM((vert - SPREAD(x(1:3), 2, 8))**2, dim=1), dim=1)
ans = Search(0.5_DFP * biunit(:, ii))

CONTAINS

! Newton iterations from xi0; true if x is in the hexahedron
PURE FUNCTION Search(xi0) RESULT(isok)
  REAL(DFP), INTENT(IN) :: xi0(3)
  !! first reference coordinates
  LOGICAL(LGT) :: isok
  !! true if a point of the hexahedron lies at x

  INTEGER(I4B), PARAMETER :: maxIter = 30
  REAL(DFP), PARAMETER :: maxXi = 1.0E+6_DFP
  REAL(DFP) :: xi(3), r(3), c23(3), vol0, y0(3), jac0(3, 3)
  INTEGER(I4B) :: iter

  isok = .FALSE.
  xi = xi0

  DO iter = 1, maxIter
    ! nearest point of the biunit hexahedron
    CALL Map(xi=MAX(-1.0_DFP, MIN(1.0_DFP, xi)), y=y0, jac=jac0)
    isok = NORM2(x(1:3) - y0) .LE. tol * length
    IF (isok) RETURN

    CALL Map(xi=xi, y=y0, jac=jac0)
    r = x(1:3) - y0
    ! converged to a point outside the hexahedron
    IF (NORM2(r) .LE. 1.0E-4_DFP * tol * length) RETURN

    c23 = VectorProduct(jac0(:, 2), jac0(:, 3))
    vol0 = DOT_PRODUCT(jac0(:, 1), c23)
    IF (ABS(vol0) .LE. zero * PRODUCT(NORM2(jac0, dim=1))) RETURN

    xi(1) = xi(1) + DOT_PRODUCT(r, c23) / vol0
    xi(2) = xi(2) &
            + DOT_PRODUCT(r, VectorProduct(jac0(:, 3), jac0(:, 1))) / vol0
    xi(3) = xi(3) &
            + DOT_PRODUCT(r, VectorProduct(jac0(:, 1), jac0(:, 2))) / vol0
    IF (MAXVAL(ABS(xi)) .GT. maxXi) RETURN
  END DO
END FUNCTION Search

! Maps reference coordinates to the hexahedron
PURE SUBROUTINE Map(xi, y, jac)
  REAL(DFP), INTENT(IN) :: xi(3)
  !! coordinates in the biunit hexahedron
  REAL(DFP), INTENT(OUT) :: y(3)
  !! point of the hexahedron
  REAL(DFP), INTENT(OUT) :: jac(3, 3)
  !! derivatives of y, column j is the derivative in direction j

  REAL(DFP) :: t(3), n(8), dn(8, 3)
  INTEGER(I4B) :: jj

  DO jj = 1, 8
    t = 1.0_DFP + biunit(:, jj) * xi
    n(jj) = 0.125_DFP * t(1) * t(2) * t(3)
    dn(jj, 1) = 0.125_DFP * biunit(1, jj) * t(2) * t(3)
    dn(jj, 2) = 0.125_DFP * biunit(2, jj) * t(1) * t(3)
    dn(jj, 3) = 0.125_DFP * biunit(3, jj) * t(1) * t(2)
  END DO
  y = MATMUL(vert, n)
  jac = MATMUL(vert, dn)
END SUBROUTINE Map

END PROCEDURE Contains_Point_Hexahedron

!----------------------------------------------------------------------------
!                                                       RefCoord_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE RefCoord_Hexahedron
REAL(DFP) :: one, mone
CHARACTER(1) :: astr

astr = refHexahedron  ! first letter, or a blank for an empty string

SELECT CASE (astr)
CASE ("U", "u")
  one = 1.0_DFP
  mone = 0.0_DFP

CASE DEFAULT
  one = 1.0_DFP
  mone = -1.0_DFP

END SELECT

ans(3, 1:4) = mone
ans(3, 5:8) = one
ans(1:2, 1:4) = RefCoord_Quadrangle(astr)
ans(1:2, 5:8) = ans(1:2, 1:4)

END PROCEDURE RefCoord_Hexahedron

!----------------------------------------------------------------------------
!                                            GetEdgeConnectivity_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeConnectivity_Hexahedron
INTEGER(I4B) :: order0, ii, jj, iface
con(1:2, 1) = [1, 2]
con(1:2, 2) = [1, 4]
con(1:2, 3) = [1, 5]
con(1:2, 4) = [2, 3]
con(1:2, 5) = [2, 6]
con(1:2, 6) = [3, 4]
con(1:2, 7) = [3, 7]
con(1:2, 8) = [4, 8]
con(1:2, 9) = [5, 6]
con(1:2, 10) = [5, 8]
con(1:2, 11) = [6, 7]
con(1:2, 12) = [7, 8]

order0 = Input(default=1_I4B, option=order)

IF (PRESENT(ncol)) ncol = 12
IF (PRESENT(nrow)) nrow = order0 + 1

jj = 8
DO iface = 1, 12
  DO ii = 1, order0 - 1
    con(2 + ii, iface) = jj + ii
  END DO
  jj = jj + order0 - 1
END DO

END PROCEDURE GetEdgeConnectivity_Hexahedron

!----------------------------------------------------------------------------
!                                            GetFaceConnectivity_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Hexahedron
INTEGER(I4B), PARAMETER :: corner(3, 8) = RESHAPE([ &
                                                  0, 0, 0, 1, 0, 0, &
                                                  1, 1, 0, 0, 1, 0, &
                                                  0, 0, 1, 1, 0, 1, &
                                                  1, 1, 1, 0, 1, 1], [3, 8])
!! vertices of the unit hexahedron

INTEGER(I4B) :: order0, tsize, ii, jj, kk, iface, v1(3), d1(3), d2(3), ijk(3)
INTEGER(I4B), ALLOCATABLE :: node(:, :, :)
REAL(DFP), ALLOCATABLE :: x(:, :, :), y(:, :, :), z(:, :, :), xyz(:, :), &
                          a(:, :), b(:, :), ab(:, :)
LOGICAL(LGT) :: isHexahedron20

con(1:4, 1) = [1, 4, 3, 2] ! back
con(1:4, 2) = [5, 6, 7, 8] ! front
con(1:4, 3) = [1, 5, 8, 4] ! left
con(1:4, 4) = [2, 3, 7, 6] ! right
con(1:4, 5) = [1, 2, 6, 5] ! bottom
con(1:4, 6) = [3, 4, 8, 7] ! top

order0 = Input(default=1_I4B, option=order)

isHexahedron20 = .FALSE.
IF (PRESENT(elemType)) &
  isHexahedron20 = elemType .EQ. TypeHexahedronNameOpt%Hexahedron20
IF (isHexahedron20) order0 = 2

tsize = MAX(4, (order0 + 1)**2)
IF (isHexahedron20) tsize = 8  ! no face centres
tsize = MIN(tsize, SIZE(con, 1))

IF (PRESENT(ncol)) ncol = 6
IF (PRESENT(nrow)) nrow = tsize

IF (tsize .LE. 4) RETURN

! node(i, j, k) is the node number at the grid point (i, j, k)
ii = order0 + 1
ALLOCATE (x(ii, ii, ii), y(ii, ii, ii), z(ii, ii, ii), node(ii, ii, ii), &
          xyz(3, ii**3), a(ii, ii), b(ii, ii), ab(2, ii**2))

DO kk = 1, order0 + 1
  DO jj = 1, order0 + 1
    DO ii = 1, order0 + 1
      x(ii, jj, kk) = REAL(ii, DFP)
      y(ii, jj, kk) = REAL(jj, DFP)
      z(ii, jj, kk) = REAL(kk, DFP)
    END DO
  END DO
END DO

CALL IJK2VEFC_Hexahedron(xi=x, eta=y, zeta=z, temp=xyz, p=order0, &
                         q=order0, r=order0)

DO ii = 1, SIZE(xyz, 2)
  ijk = NINT(xyz(:, ii))
  node(ijk(1), ijk(2), ijk(3)) = ii
END DO

! ab(:, ii) is the grid point of the iith node of a quadrangle
DO jj = 1, order0 + 1
  DO ii = 1, order0 + 1
    a(ii, jj) = REAL(ii - 1, DFP)
    b(ii, jj) = REAL(jj - 1, DFP)
  END DO
END DO

CALL IJ2VEFC_Quadrangle_AntiClockwise(xi=a, eta=b, temp=ab, p=order0, &
                                      q=order0, startNode=1_I4B)

! d1 and d2 point from the first vertex of the face to the second and the
! fourth
DO iface = 1, 6
  v1 = corner(:, con(1, iface))
  d1 = corner(:, con(2, iface)) - v1
  d2 = corner(:, con(4, iface)) - v1

  DO ii = 5, tsize
    ijk = 1 + order0 * v1 + NINT(ab(1, ii)) * d1 + NINT(ab(2, ii)) * d2
    con(ii, iface) = node(ijk(1), ijk(2), ijk(3))
  END DO
END DO

DEALLOCATE (x, y, z, node, xyz, a, b, ab)

END PROCEDURE GetFaceConnectivity_Hexahedron

!----------------------------------------------------------------------------
!                                               GetFaceElemType_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Hexahedron1
INTEGER(I4B) :: elemType0
elemType0 = Input(default=TypeHexahedronNameOpt%Hexahedron8, option=elemType)

SELECT CASE (elemType0)
CASE (TypeHexahedronNameOpt%Hexahedron8)

  IF (PRESENT(faceElemType)) &
    faceElemType(1:6) = TypeQuadrangleNameOpt%Quadrangle4
  IF (PRESENT(tFaceNodes)) tFaceNodes(1:6) = 4_I4B

CASE (TypeHexahedronNameOpt%Hexahedron20)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:6) = TypeQuadrangleNameOpt%Quadrangle8
  IF (PRESENT(tFaceNodes)) tFaceNodes(1:6) = 8_I4B

CASE (TypeHexahedronNameOpt%Hexahedron27)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:6) = TypeQuadrangleNameOpt%Quadrangle9
  IF (PRESENT(tFaceNodes)) tFaceNodes(1:6) = 9_I4B

CASE (TypeHexahedronNameOpt%Hexahedron64)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:6) = TypeQuadrangleNameOpt%Quadrangle16
  IF (PRESENT(tFaceNodes)) tFaceNodes(1:6) = 16_I4B

CASE (TypeHexahedronNameOpt%Hexahedron125)
  IF (PRESENT(faceElemType)) &
    faceElemType(1:6) = TypeQuadrangleNameOpt%Quadrangle25
  IF (PRESENT(tFaceNodes)) tFaceNodes(1:6) = 25_I4B

CASE DEFAULT
  IF (PRESENT(faceElemType)) faceElemType(1:6) = 0_I4B
  IF (PRESENT(tFaceNodes)) tFaceNodes(1:6) = 0_I4B

END SELECT
END PROCEDURE GetFaceElemType_Hexahedron1

!----------------------------------------------------------------------------
!                                                 GetFaceElemType_Hexahedron
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Hexahedron2
SELECT CASE (elemType)
CASE (TypeHexahedronNameOpt%Hexahedron8)
  faceElemType = TypeQuadrangleNameOpt%Quadrangle4
  tFaceNodes = 4_I4B

CASE (TypeHexahedronNameOpt%Hexahedron20)
  faceElemType = TypeQuadrangleNameOpt%Quadrangle8
  tFaceNodes = 8_I4B

CASE (TypeHexahedronNameOpt%Hexahedron27)
  faceElemType = TypeQuadrangleNameOpt%Quadrangle9
  tFaceNodes = 9_I4B

CASE (TypeHexahedronNameOpt%Hexahedron64)
  faceElemType = TypeQuadrangleNameOpt%Quadrangle16
  tFaceNodes = 16_I4B

CASE (TypeHexahedronNameOpt%Hexahedron125)
  faceElemType = TypeQuadrangleNameOpt%Quadrangle25
  tFaceNodes = 25_I4B

CASE DEFAULT
  faceElemType = 0_I4B
  tFaceNodes = 0_I4B
END SELECT
END PROCEDURE GetFaceElemType_Hexahedron2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
