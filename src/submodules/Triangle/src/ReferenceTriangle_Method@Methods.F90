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
! date:  2 March 2021
! summary: This submodule contains methods for [[ReferenceTriangle_]]

SUBMODULE(ReferenceTriangle_Method) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE ArangeUtility, ONLY: Arange
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: TypeLineNameOpt
USE BaseType, ONLY: TypePointNameOpt
USE BaseType, ONLY: TypeTriangleNameOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: INT8
USE InputUtility, ONLY: Input
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE MiscUtility, ONLY: Int2Str
USE ProductUtility, ONLY: VectorProduct
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceElement_Method, ONLY: RefTopoReallocate
USE ReferenceLine_Method, ONLY: ElementOrder_Line
USE ReferenceLine_Method, ONLY: ElementType_Line
USE StringUtility, ONLY: UpperCase
USE Triangle_Method, ONLY: triangle_angles_2d
USE Triangle_Method, ONLY: triangle_angles_3d
USE Triangle_Method, ONLY: triangle_area_2d
USE Triangle_Method, ONLY: triangle_area_3d
USE Triangle_Method, ONLY: triangle_area_vector_3d
USE Triangle_Method, ONLY: triangle_barycentric_2d
USE Triangle_Method, ONLY: triangle_centroid_2d
USE Triangle_Method, ONLY: triangle_centroid_3d
USE Triangle_Method, ONLY: triangle_circumcenter
USE Triangle_Method, ONLY: triangle_circumcenter_2d
USE Triangle_Method, ONLY: triangle_circumcircle_2d
USE Triangle_Method, ONLY: triangle_circumradius_2d
USE Triangle_Method, ONLY: triangle_contains_line_exp_3d
USE Triangle_Method, ONLY: triangle_contains_line_par_3d
USE Triangle_Method, ONLY: triangle_diameter_2d
USE Triangle_Method, ONLY: triangle_edge_length_2d
USE Triangle_Method, ONLY: triangle_incenter_2d
USE Triangle_Method, ONLY: triangle_incircle_2d
USE Triangle_Method, ONLY: triangle_inradius_2d
USE Triangle_Method, ONLY: triangle_orthocenter_2d
USE Triangle_Method, ONLY: triangle_point_dist_2d
USE Triangle_Method, ONLY: triangle_point_dist_3d
USE Triangle_Method, ONLY: triangle_point_near_2d
USE Triangle_Method, ONLY: triangle_sample
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle
USE TriangleInterpolationUtility, ONLY: LagrangeDOF_Triangle
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                     ElementName_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Triangle
SELECT CASE (elemType)
CASE (TypeTriangleNameOpt%Triangle3)
  ans = "Triangle3"
CASE (TypeTriangleNameOpt%Triangle6)
  ans = "Triangle6"
CASE (TypeTriangleNameOpt%Triangle9)
  ans = "Triangle9"
CASE (TypeTriangleNameOpt%Triangle10)
  ans = "Triangle10"
CASE (TypeTriangleNameOpt%Triangle12)
  ans = "Triangle12"
CASE (TypeTriangleNameOpt%Triangle15a)
  ans = "Triangle15a"
CASE (TypeTriangleNameOpt%Triangle15b)
  ans = "Triangle15b"
CASE (TypeTriangleNameOpt%Triangle21)
  ans = "Triangle21"
CASE DEFAULT
  ans = "NONE"
END SELECT
END PROCEDURE ElementName_Triangle

!----------------------------------------------------------------------------
!                                                     FacetTopology_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetTopology_Triangle
INTEGER(I4B) :: order, ii, lineType
INTEGER(I4B), ALLOCATABLE :: con(:, :)

order = ElementOrder_Triangle(elemType)
! not a triangle: there are no edges to build
IF (order .EQ. 0_I4B) RETURN

CALL Reallocate(con, order + 1, 3)
CALL GetFaceConnectivity_Triangle(con=con, order=order)
lineType = ElementType_Line("Line"//Int2Str(order + 1))

DO ii = 1, 3
  ans(ii)%nptrs = nptrs(con(:, ii))
  ans(ii)%xiDimension = 1
  ans(ii)%name = lineType
END DO

IF (ALLOCATED(con)) DEALLOCATE (con)

END PROCEDURE FacetTopology_Triangle

!----------------------------------------------------------------------------
!                                                    TotalEntities_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalEntities_Triangle
ans(2:4) = [3, 1, 0]
ans(1) = TotalNodesInElement_Triangle(elemType)
END PROCEDURE TotalEntities_Triangle

!----------------------------------------------------------------------------
!                                              TotalNodesInElement_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalNodesInElement_Triangle
SELECT CASE (elemType)
CASE (TypeTriangleNameOpt%Triangle3)
  ans = 3
CASE (TypeTriangleNameOpt%Triangle6)
  ans = 6
CASE (TypeTriangleNameOpt%Triangle9)
  ans = 9
CASE (TypeTriangleNameOpt%Triangle10)
  ans = 10
CASE (TypeTriangleNameOpt%Triangle12)
  ans = 12
CASE (TypeTriangleNameOpt%Triangle15a)
  ans = 15
CASE (TypeTriangleNameOpt%Triangle15b)
  ans = 15
CASE (TypeTriangleNameOpt%Triangle21)
  ans = 21
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Triangle

!----------------------------------------------------------------------------
!                                                     ElementOrder_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Triangle
SELECT CASE (elemType)
CASE (TypeTriangleNameOpt%Triangle3)
  ans = 1
CASE (TypeTriangleNameOpt%Triangle6)
  ans = 2
CASE (TypeTriangleNameOpt%Triangle9)
  ans = 3
CASE (TypeTriangleNameOpt%Triangle10)
  ans = 3
CASE (TypeTriangleNameOpt%Triangle12)
  ans = 4
CASE (TypeTriangleNameOpt%Triangle15a)
  ans = 4
CASE (TypeTriangleNameOpt%Triangle15b)
  ans = 5
CASE (TypeTriangleNameOpt%Triangle21)
  ans = 5
CASE (TypeTriangleNameOpt%Triangle18, TypeTriangleNameOpt%Triangle28)
  ans = 6
CASE (TypeTriangleNameOpt%Triangle21b, TypeTriangleNameOpt%Triangle36)
  ans = 7
CASE (TypeTriangleNameOpt%Triangle24, TypeTriangleNameOpt%Triangle45)
  ans = 8
CASE (TypeTriangleNameOpt%Triangle27, TypeTriangleNameOpt%Triangle55)
  ans = 9
CASE (TypeTriangleNameOpt%Triangle30, TypeTriangleNameOpt%Triangle66)
  ans = 10
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementOrder_Triangle

!----------------------------------------------------------------------------
!                                                     ElementType_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementType_Triangle
SELECT CASE (elemName)
CASE ("Triangle3", "Triangle")
  ans = TypeTriangleNameOpt%Triangle3
CASE ("Triangle6")
  ans = TypeTriangleNameOpt%Triangle6
CASE ("Triangle9")
  ans = TypeTriangleNameOpt%Triangle9
CASE ("Triangle10")
  ans = TypeTriangleNameOpt%Triangle10
CASE ("Triangle12")
  ans = TypeTriangleNameOpt%Triangle12
CASE ("Triangle15a", "Triangle15")
  ans = TypeTriangleNameOpt%Triangle15a
CASE ("Triangle15b")
  ans = TypeTriangleNameOpt%Triangle15b
CASE ("Triangle21")
  ans = TypeTriangleNameOpt%Triangle21
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Triangle

!----------------------------------------------------------------------------
!                                                    FacetElements_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Triangle1
INTEGER(I4B) :: ii, istart, tsize, jj
TYPE(ReferenceTopology_) :: topo

istart = refelem%entityCounts(1)

ans(1)%xij = InterpolationPoint_Line( &
             order=refelem%order, &
             ipType=refelem%interpolationPointType, &
             layout="VEFC")

ans(1)%interpolationPointType = refelem%interpolationPointType
ans(1)%nsd = refelem%nsd
DO ii = 2, 3
  ans(ii)%xij = ans(1)%xij
  ans(ii)%interpolationPointType = ans(1)%interpolationPointType
  ans(ii)%nsd = ans(1)%nsd
END DO

DO ii = 1, 3
  topo = refelem%topology(istart + ii)
  tsize = SIZE(topo%nptrs)
  ans(ii)%xiDimension = topo%xiDimension
  ans(ii)%name = topo%name
  ans(ii)%order = ElementOrder_Line(elemType=topo%name)
  ans(ii)%entityCounts = [tsize, 1, 0, 0]

  ALLOCATE (ans(ii)%topology(tsize + 1))
  DO jj = 1, tsize
    ans(ii)%topology(jj) = ReferenceTopology( &
                           nptrs=topo%nptrs(jj:jj), &
                           name=TypePointNameOpt%Point)
  END DO

  ans(ii)%topology(tsize + 1) = ReferenceTopology( &
                                nptrs=topo%nptrs, name=topo%name)
END DO

CALL DEALLOCATE (topo)

END PROCEDURE FacetElements_Triangle1

!----------------------------------------------------------------------------
!                                                    FacetElements_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Triangle2
INTEGER(I4B) :: ii, jj, order
INTEGER(I4B), ALLOCATABLE :: facecon(:, :)

order = ElementOrder_Triangle(elemType)
! not a triangle: there are no facets to build
IF (order .EQ. 0_I4B) RETURN

CALL Reallocate(facecon, order + 1, 3)
CALL GetFaceConnectivity_Triangle(con=facecon, order=order)
!! The edges are according to gmsh
!! [1,2], [2,3], [3,1]

DO ii = 1, 3

  ans(ii)%xiDimension = 1
  ans(ii)%order = order
  ans(ii)%name = ElementType_Line("Line"//ToString(order + 1))
  ans(ii)%interpolationPointType = TypeInterpolationOpt%Equidistance
  ans(ii)%xij = InterpolationPoint_Line( &
                order=ans(ii)%order, &
                ipType=ans(ii)%interpolationPointType, &
                layout="VEFC")

  ans(ii)%nsd = nsd
  ans(ii)%entityCounts = [order + 1, 1, 0, 0]
  ALLOCATE (ans(ii)%topology(order + 2))

  DO jj = 1, order + 1
    ans(ii)%topology(jj) = ReferenceTopology(nptrs=facecon(jj:jj, ii), &
                                             name=TypePointNameOpt%Point)
  END DO

  ans(ii)%topology(order + 2) = ReferenceTopology(nptrs=facecon(:, ii), &
                                                  name=ans(ii)%name)

END DO

IF (ALLOCATED(facecon)) DEALLOCATE (facecon)

END PROCEDURE FacetElements_Triangle2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate_Ref_Triangle
REAL(DFP) :: unit_xij(2, 3), biunit_xij(2, 3)
INTEGER(I4B) :: facecon(2, 3), ii

CALL DEALLOCATE (obj)

unit_xij = RefCoord_Triangle("UNIT")
biunit_xij = RefCoord_Triangle("BIUNIT")

IF (PRESENT(xij)) THEN
  obj%xij = xij(1:2, 1:3)
  IF (ALL(obj%xij(1:2, 1:3) .approxeq. unit_xij)) THEN
    obj%domainName = "UNIT"
  ELSE IF (ALL(obj%xij(1:2, 1:3) .approxeq. biunit_xij)) THEN
    obj%domainName = "BIUNIT"
  ELSE
    obj%domainName = "GENERAL"
  END IF

ELSE

  IF (PRESENT(domainName)) THEN
    obj%domainName = UpperCase(domainName)
    IF (obj%domainName .EQ. "UNIT" .OR. obj%domainName .EQ. "BIUNIT") THEN
      obj%xij = RefCoord_Triangle(obj%domainName)
    ELSE
      ! the name is unknown, so the vertices default to the UNIT triangle
      obj%xij = unit_xij
    END IF
  ELSE
    obj%domainName = "UNIT"
    obj%xij = RefCoord_Triangle(obj%domainName)
  END IF

END IF

obj%entityCounts = [3, 3, 1, 0]
obj%xiDimension = 2
obj%name = TypeTriangleNameOpt%Triangle3
obj%order = 1
obj%nsd = nsd

ALLOCATE (obj%topology(7))
obj%topology(1) = ReferenceTopology([1], TypePointNameOpt%Point)
obj%topology(2) = ReferenceTopology([2], TypePointNameOpt%Point)
obj%topology(3) = ReferenceTopology([3], TypePointNameOpt%Point)

CALL GetFaceConnectivity_Triangle(con=facecon, order=1)

DO ii = 1, 3
  obj%topology(3 + ii) = ReferenceTopology(facecon(1:2, ii), &
                                           TypeLineNameOpt%Line2)
END DO

obj%topology(7) = ReferenceTopology([1, 2, 3], TypeTriangleNameOpt%Triangle3)

obj%highOrderElement => HighorderElement_Triangle
END PROCEDURE Initiate_Ref_Triangle

!----------------------------------------------------------------------------
!                                                          ReferenceTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Triangle
CALL Initiate_Ref_Triangle(obj=obj, nsd=nsd, xij=xij, domainName=domainName)
END PROCEDURE Reference_Triangle

!----------------------------------------------------------------------------
!                                                          ReferenceTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Triangle_Pointer
ALLOCATE (obj)
CALL Initiate_Ref_Triangle(obj=obj, nsd=nsd, xij=xij, domainName=domainName)
END PROCEDURE Reference_Triangle_Pointer

!----------------------------------------------------------------------------
!                                                           LagrangeElement
!----------------------------------------------------------------------------

MODULE PROCEDURE HighorderElement_Triangle
INTEGER(I4B) :: lineType, ii, nns
INTEGER(I4B), ALLOCATABLE :: facecon(:, :)

CALL DEALLOCATE (obj)

obj%xij = InterpolationPoint_Triangle( &
          xij=refelem%xij(:, 1:3), &
          order=order, &
          ipType=ipType, &
          layout="VEFC")

obj%domainName = refelem%domainName
obj%nsd = refelem%nsd
obj%highOrderElement => refelem%highOrderElement
obj%order = order
obj%interpolationPointType = ipType
obj%xiDimension = refelem%xiDimension
nns = LagrangeDOF_Triangle(order=order)
obj%name = ElementType_Triangle("Triangle"//Int2Str(nns))
obj%entityCounts = TotalEntities_Triangle(obj%name)
ii = SUM(obj%entityCounts)
CALL RefTopoReallocate(obj%topology, ii)

DO ii = 1, obj%entityCounts(1)
  obj%topology(ii) = ReferenceTopology([ii], TypePointNameOpt%Point)
END DO

CALL Reallocate(facecon, order + 1, obj%entityCounts(2))
CALL GetFaceConnectivity_Triangle(con=facecon, order=order)

lineType = ElementType_Line("Line"//Int2Str(order + 1))
ii = obj%entityCounts(1)
obj%topology(ii + 1) = ReferenceTopology(facecon(:, 1), lineType)
obj%topology(ii + 2) = ReferenceTopology(facecon(:, 2), lineType)
obj%topology(ii + 3) = ReferenceTopology(facecon(:, 3), lineType)

ii = ii + obj%entityCounts(2)
obj%topology(ii + 1) = ReferenceTopology(Arange(1_I4B, nns), obj%name)

IF (ALLOCATED(facecon)) DEALLOCATE (facecon)
END PROCEDURE HighorderElement_Triangle

!----------------------------------------------------------------------------
!                                                            MeasureSimplex
!----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Triangle
ans = Triangle_Area(refelem, xij)
END PROCEDURE Measure_Simplex_Triangle

!----------------------------------------------------------------------------
!                                                           Triangle_Angles
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Angles
IF (refelem%nsd .EQ. 2) THEN
  ans = triangle_angles_2d(xij(1:2, 1:3))
ELSE
  ans = triangle_angles_3d(xij(1:3, 1:3))
END IF
END PROCEDURE Triangle_Angles

!----------------------------------------------------------------------------
!                                                             Triangle_Area
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Area
IF (refelem%nsd .EQ. 2) THEN
  ans = triangle_area_2d(xij(1:2, 1:3))
ELSE IF (refelem%nsd .EQ. 3) THEN
  ans = triangle_area_3d(xij(1:3, 1:3))
END IF
END PROCEDURE Triangle_Area

!----------------------------------------------------------------------------
!                                                        Triangle_ArealVector
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_ArealVector
IF (refelem%nsd .EQ. 2) THEN
  ans(1:2) = 0.0_DFP
  ans(3) = triangle_area_2d(xij(1:2, 1:3))
ELSE IF (refelem%nsd .EQ. 3) THEN
  ans = triangle_area_vector_3d(xij(1:3, 1:3))
END IF
END PROCEDURE Triangle_ArealVector

!----------------------------------------------------------------------------
!                                                       Triangle_Barycentric
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Barycentric
REAL(DFP) :: e1(3), e2(3), r(3), normal(3), nn

IF (refelem%nsd .EQ. 3) THEN
  e1 = xij(1:3, 2) - xij(1:3, 1)
  e2 = xij(1:3, 3) - xij(1:3, 1)
  r = x(1:3) - xij(1:3, 1)
  normal = VectorProduct(e1, e2)
  nn = DOT_PRODUCT(normal, normal)
  ans = 0.0_DFP
  IF (nn .GT. 0.0_DFP) THEN
    ans(2) = DOT_PRODUCT(VectorProduct(r, e2), normal) / nn
    ans(3) = DOT_PRODUCT(VectorProduct(e1, r), normal) / nn
    ans(1) = 1.0_DFP - ans(2) - ans(3)
  END IF
ELSE
  ans = triangle_barycentric_2d(xij(1:2, 1:3), x(1:2))
END IF

END PROCEDURE Triangle_Barycentric

!----------------------------------------------------------------------------
!                                                         Triangle_Centroid
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Centroid
IF (refelem%nsd .EQ. 2) THEN
  ans(3) = 0.0_DFP
  ans(1:2) = triangle_centroid_2d(xij)
ELSE
  ans = triangle_centroid_3d(xij)
END IF
END PROCEDURE Triangle_Centroid

!----------------------------------------------------------------------------
!                                                      Triangle_Circumcentre
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Circumcentre
IF (refelem%nsd .EQ. 2) THEN
  ans(3) = 0.0_DFP
  ans(1:2) = triangle_circumcenter_2d(xij)
ELSE
  ans = triangle_circumcenter(3_I4B, xij)
END IF
END PROCEDURE Triangle_Circumcentre

!----------------------------------------------------------------------------
!                                                      Triangle_Circumcircle
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Circumcircle
IF (refelem%nsd .EQ. 3) THEN
  ans(1) = CircumRadius(refelem=refelem, xij=xij)
  ans(2:4) = math%zero
  IF (ans(1) .GT. math%zero) THEN
    ans(2:4) = CircumCenter(refelem=refelem, xij=xij)
  END IF
ELSE
  ans(4) = math%zero
  CALL triangle_circumcircle_2d(xij, ans(1), ans(2:3))
END IF
END PROCEDURE Triangle_Circumcircle

!----------------------------------------------------------------------------
!                                                     Triangle_Circumradius
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Circumradius
REAL(DFP) :: area0

IF (refelem%nsd .EQ. 3) THEN
  area0 = triangle_area_3d(xij(1:3, 1:3))
  ans = -1.0_DFP
  IF (area0 .GT. 0.0_DFP) THEN
    ans = PRODUCT(EdgeLength(refelem=refelem, xij=xij)) / (4.0_DFP * area0)
  END IF
ELSE
  ans = triangle_circumradius_2d(xij)
END IF
END PROCEDURE Triangle_Circumradius

!----------------------------------------------------------------------------
!                                                   Triangle_Contains_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Contains_Line
IF (parametricLine) THEN
  CALL triangle_contains_line_par_3d(xij, x1, x2, &
                                     inside, xint)
ELSE
  CALL triangle_contains_line_exp_3d(xij, x1, x2, &
                                     inside, xint)
END IF
END PROCEDURE Triangle_Contains_Line

!----------------------------------------------------------------------------
!                                                    Triangle_Contains_Point
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Contains_Point
REAL(DFP), PARAMETER :: tol = SQRT(EPSILON(1.0_DFP))
REAL(DFP), PARAMETER :: zero = 10.0_DFP * EPSILON(1.0_DFP)
!! a smaller relative area is only rounding error
REAL(DFP) :: xi(3), height, e1(2), e2(2), r(2), det, vert(3, 3)
INTEGER(I4B) :: nrow

IF (refelem%nsd .EQ. 3) THEN
  ! rows that are not in xij are zero
  nrow = MIN(3, SIZE(xij, 1))
  vert = 0.0_DFP
  vert(1:nrow, 1:3) = xij(1:nrow, 1:3)
  xi = Barycentric(refelem=refelem, xij=vert, x=x)
  ! distance between x and the plane of the triangle
  height = NORM2(x(1:3) - MATMUL(vert, xi))
  ! the sum of xi is 0 if the Area of the triangle is zero
  ans = (SUM(xi) .GT. 0.5_DFP) .AND. &
        ALL(xi .GE. -tol) .AND. &
        height .LE. tol * MAXVAL(EdgeLength(refelem=refelem, xij=vert))
ELSE
  e1 = xij(1:2, 2) - xij(1:2, 1)
  e2 = xij(1:2, 3) - xij(1:2, 1)
  r = x(1:2) - xij(1:2, 1)
  ! twice the signed Area of the triangle
  det = e1(1) * e2(2) - e1(2) * e2(1)
  ans = .FALSE.
  IF (ABS(det) .GT. zero * NORM2(e1) * NORM2(e2)) THEN
    xi(2) = (r(1) * e2(2) - r(2) * e2(1)) / det
    xi(3) = (e1(1) * r(2) - e1(2) * r(1)) / det
    xi(1) = 1.0_DFP - xi(2) - xi(3)
    ans = ALL(xi .GE. -tol)
  END IF
END IF
END PROCEDURE Triangle_Contains_Point

!----------------------------------------------------------------------------
!                                                         Triangle_Diameter
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Diameter
REAL(DFP) :: rvar(3)

IF (refelem%nsd .EQ. 3) THEN
  rvar = EdgeLength(refelem=refelem, xij=xij)
  IF (2.0_DFP * MAXVAL(rvar)**2 .GE. SUM(rvar**2)) THEN
    ! right or obtuse triangle, or a triangle with zero Area
    ans = MAXVAL(rvar)
  ELSE
    ans = 2.0_DFP * CircumRadius(refelem=refelem, xij=xij)
  END IF
ELSE
  ans = triangle_diameter_2d(xij(1:2, 1:3))
END IF
END PROCEDURE Triangle_Diameter

!----------------------------------------------------------------------------
!                                                       Triangle_Edge_Length
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Edge_Length
IF (refelem%nsd .EQ. 3) THEN
  ans(1) = NORM2(xij(1:3, 2) - xij(1:3, 1))
  ans(2) = NORM2(xij(1:3, 3) - xij(1:3, 2))
  ans(3) = NORM2(xij(1:3, 1) - xij(1:3, 3))
ELSE
  ans = triangle_edge_length_2d(xij(1:2, 1:3))
END IF
END PROCEDURE Triangle_Edge_Length

!----------------------------------------------------------------------------
!                                                        Triangle_Incenter
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Incenter
REAL(DFP) :: rvar(3)

IF (refelem%nsd .EQ. 3) THEN
  rvar = EdgeLength(refelem=refelem, xij=xij)
  IF (SUM(rvar) .GT. 0.0_DFP) THEN
    ! the weight of a vertex is the length of the opposite edge
    ans = (rvar(2) * xij(1:3, 1) + rvar(3) * xij(1:3, 2) &
           + rvar(1) * xij(1:3, 3)) / SUM(rvar)
  ELSE
    ans = xij(1:3, 1)
  END IF
ELSE
  ans(3) = 0.0_DFP
  ans(1:2) = triangle_incenter_2d(xij(1:2, 1:3))
END IF
END PROCEDURE Triangle_Incenter

!----------------------------------------------------------------------------
!                                                         Triangle_Incircle
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Incircle
IF (refelem%nsd .EQ. 3) THEN
  ans(1) = Inradius(refelem=refelem, xij=xij)
  ans(2:4) = Incenter(refelem=refelem, xij=xij)
ELSE
  ans(4) = 0.0_DFP
  CALL triangle_incircle_2d(xij(1:2, 1:3), ans(1), ans(2:3))
END IF
END PROCEDURE Triangle_Incircle

!----------------------------------------------------------------------------
!                                                          Triangle_Inradius
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Inradius
REAL(DFP) :: perimeter

IF (refelem%nsd .EQ. 3) THEN
  perimeter = SUM(EdgeLength(refelem=refelem, xij=xij))
  ans = 0.0_DFP
  IF (perimeter .GT. 0.0_DFP) THEN
    ans = 2.0_DFP * triangle_area_3d(xij(1:3, 1:3)) / perimeter
  END IF
ELSE
  ans = triangle_inradius_2d(xij(1:2, 1:3))
END IF
END PROCEDURE Triangle_Inradius

!----------------------------------------------------------------------------
!                                                      Triangle_Orthocenter
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Orthocenter
IF (refelem%nsd .EQ. 3) THEN
  ans = HUGE(1.0_DFP)
  IF (triangle_area_3d(xij(1:3, 1:3)) .GT. 0.0_DFP) THEN
    ans = SUM(xij(1:3, 1:3), dim=2) &
          - 2.0_DFP * CircumCenter(refelem=refelem, xij=xij)
  END IF
ELSE
  ans(3) = 0.0_DFP
  ans(1:2) = triangle_orthocenter_2d(xij(1:2, 1:3))
END IF
END PROCEDURE Triangle_Orthocenter

!----------------------------------------------------------------------------
!                                                       Triangle_Point_Dist
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Point_Dist
IF (refelem%nsd .EQ. 2) THEN
  ans = triangle_point_dist_2d(xij(1:2, 1:3), x(1:2))
ELSE
  ans = triangle_point_dist_3d(xij(1:3, 1:3), x(1:3))
END IF
END PROCEDURE Triangle_Point_Dist

!----------------------------------------------------------------------------
!                                                Triangle_Get_Nearest_Point
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Get_Nearest_Point
REAL(DFP) :: edge(3), pn(3), edge2, dist0, s
INTEGER(I4B) :: ii

IF (refelem%nsd .EQ. 3) THEN
  dist = HUGE(dist)
  DO ii = 1, 3
    edge = xij(1:3, MOD(ii, 3) + 1) - xij(1:3, ii)
    edge2 = DOT_PRODUCT(edge, edge)
    s = 0.0_DFP
    IF (edge2 .GT. 0.0_DFP) THEN
      s = DOT_PRODUCT(x(1:3) - xij(1:3, ii), edge) / edge2
      s = MIN(MAX(s, 0.0_DFP), 1.0_DFP)
    END IF
    pn = xij(1:3, ii) + s * edge
    dist0 = NORM2(x(1:3) - pn)
    IF (dist0 .LT. dist) THEN
      dist = dist0
      xn(1:3) = pn
    END IF
  END DO
ELSE
  CALL triangle_point_near_2d(xij(1:2, 1:3), x(1:2), xn(1:2), dist)
END IF
END PROCEDURE Triangle_Get_Nearest_Point

!----------------------------------------------------------------------------
!                                                      Triangle_Random_Point
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Random_Point
! vertices of the unit triangle
REAL(DFP), PARAMETER :: unit(2, 3) = RESHAPE( &
                        [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
                         1.0_DFP], [2, 3])
REAL(DFP) :: xi(2, n)
INTEGER(I4B) :: seed0, ii

seed0 = Input(default=1_I4B, option=seed)

IF (refelem%nsd .EQ. 3) THEN
  xi = triangle_sample(unit, n, seed0)
  DO ii = 1, n
    ans(:, ii) = xij(1:3, 1) + xi(1, ii) * (xij(1:3, 2) - xij(1:3, 1)) &
                 + xi(2, ii) * (xij(1:3, 3) - xij(1:3, 1))
  END DO
ELSE
  ans = 0.0_DFP
  ans(1:2, 1:n) = triangle_sample(xij(1:2, 1:3), n, seed0)
END IF
END PROCEDURE Triangle_Random_Point

!----------------------------------------------------------------------------
!                                                          Triangle_Quality
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_Quality
REAL(DFP) :: rvar(3)

SELECT CASE (measure)

CASE (QualityMeasure%Area)
  ans = Area(refelem=refelem, xij=xij)

CASE (QualityMeasure%maxangle)
  ans = MAXVAL(Angles(refelem=refelem, xij=xij))

CASE (QualityMeasure%minangle)
  ans = MINVAL(Angles(refelem=refelem, xij=xij))

CASE (QualityMeasure%angleratio)
  ans = 3.0_DFP * MINVAL(Angles(refelem=refelem, xij=xij)) / math%pi

CASE (QualityMeasure%radiusRatio)
  ans = 2.0_DFP * Inradius(refelem=refelem, xij=xij) &
        /CircumRadius(refelem=refelem, xij=xij)

CASE (QualityMeasure%edgeRatio)
  rvar = EdgeLength(refelem=refelem, xij=xij)
  ans = MINVAL(rvar) / MAXVAL(rvar)

CASE (QualityMeasure%aspectRatio)
  rvar = EdgeLength(refelem=refelem, xij=xij)
  ans = MAXVAL(rvar) * SUM(rvar) &
        /(4.0_DFP * SQRT(3.0_DFP) * Area(refelem=refelem, xij=xij))

CASE (QualityMeasure%ScaledJacobian)
  rvar = EdgeLength(refelem=refelem, xij=xij)
  ! product of the two edges at each vertex
  rvar = rvar * CSHIFT(rvar, 1)
  ans = 0.0_DFP
  IF (MINVAL(rvar) .GT. 0.0_DFP) THEN
    ans = 4.0_DFP * Area(refelem=refelem, xij=xij) &
          /(SQRT(3.0_DFP) * MAXVAL(rvar))
  END IF

CASE DEFAULT
  ans = 0.0_DFP
END SELECT
END PROCEDURE Triangle_Quality

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE TriangleArea3D
INTEGER(I4B), PARAMETER :: dim_num = 3
REAL(DFP) :: cross(dim_num)

! Compute the cross product vector.
cross(1) = (t(2, 2) - t(2, 1)) * (t(3, 3) - t(3, 1)) &
           - (t(3, 2) - t(3, 1)) * (t(2, 3) - t(2, 1))
cross(2) = (t(3, 2) - t(3, 1)) * (t(1, 3) - t(1, 1)) &
           - (t(1, 2) - t(1, 1)) * (t(3, 3) - t(3, 1))
cross(3) = (t(1, 2) - t(1, 1)) * (t(2, 3) - t(2, 1)) &
           - (t(2, 2) - t(2, 1)) * (t(1, 3) - t(1, 1))
ans = 0.5_DFP * SQRT(SUM(cross(1:3)**2))
END PROCEDURE TriangleArea3D

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

MODULE PROCEDURE TriangleArea2D
ans = 0.5_DFP * ( &
      t(1, 1) * (t(2, 2) - t(2, 3)) &
      + t(1, 2) * (t(2, 3) - t(2, 1)) &
      + t(1, 3) * (t(2, 1) - t(2, 2)))
END PROCEDURE TriangleArea2D

!----------------------------------------------------------------------------
!                                              GetEdgeConnectivity_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeConnectivity_Triangle
INTEGER(I4B) :: order0, ii, jj, iface

order0 = Input(default=1_I4B, option=order)
jj = 3

IF (PRESENT(ncol)) ncol = 3
IF (PRESENT(nrow)) nrow = 1 + order0

con(1:2, 1) = [1, 2]
con(1:2, 2) = [1, 3]
con(1:2, 3) = [2, 3]

iface = 1
DO ii = 1, order0 - 1
  jj = jj + 1
  con(2 + ii, iface) = jj
END DO

iface = 3
DO ii = 1, order0 - 1
  jj = jj + 1
  con(2 + ii, iface) = jj
END DO

iface = 2
DO ii = 1, order0 - 1
  jj = jj + 1
  con(2 + ii, iface) = jj
END DO

END PROCEDURE GetEdgeConnectivity_Triangle

!----------------------------------------------------------------------------
!                                               GetFaceConnectivity_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Triangle
INTEGER(I4B) :: order0, ii, jj, iface

order0 = Input(default=math%one_i, option=order)

jj = 3

IF (PRESENT(ncol)) ncol = 3
IF (PRESENT(nrow)) nrow = 1 + order0

con(1:2, 1) = [1, 2]
con(1:2, 2) = [2, 3]
con(1:2, 3) = [3, 1]

iface = 1
DO ii = 1, order0 - 1
  jj = jj + 1
  con(2 + ii, iface) = jj
END DO

iface = 2
DO ii = 1, order0 - 1
  jj = jj + 1
  con(2 + ii, iface) = jj
END DO

iface = 3
DO ii = 1, order0 - 1
  jj = jj + 1
  con(2 + ii, iface) = jj
END DO

END PROCEDURE GetFaceConnectivity_Triangle

!----------------------------------------------------------------------------
!                                                         RefTriangleCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE RefTriangleCoord
CHARACTER(1) :: astr

astr = refTriangle(1:1)

SELECT CASE (astr)
CASE ("B", "b")
  ans(1:2, 1) = [-1.0_DFP, -1.0_DFP]
  ans(1:2, 2) = [1.0_DFP, -1.0_DFP]
  ans(1:2, 3) = [-1.0_DFP, 1.0_DFP]

CASE ("U", "u")
  ans(1:2, 1) = [0.0_DFP, 0.0_DFP]
  ans(1:2, 2) = [1.0_DFP, 0.0_DFP]
  ans(1:2, 3) = [0.0_DFP, 1.0_DFP]

CASE DEFAULT
  ans(1:2, 1:3) = math%zero
END SELECT
END PROCEDURE RefTriangleCoord

!----------------------------------------------------------------------------
!                                               FaceShapeMetaData_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FaceShapeMetaData_Triangle
INTEGER(I4B), PARAMETER :: HelpFaceData_Triangle(2, 3) = &
                           RESHAPE([2, 3, 3, 1, 1, 2], [2, 3])

INTEGER(I4B) :: a(3), localFaces0(3)

a(1) = MINLOC(face, 1)
a(2) = HelpFaceData_Triangle(1, a(1))  ! b
a(3) = HelpFaceData_Triangle(2, a(1))  ! c

localFaces0 = face(a)
IF (PRESENT(localFaces)) THEN
  localFaces(1:3) = localFaces0
END IF

sorted_face(1) = localFaces0(1)

IF (localFaces0(2) .LT. localFaces0(3)) THEN
  sorted_face(2) = localFaces0(2)
  sorted_face(3) = localFaces0(3)

  IF (PRESENT(faceOrient)) THEN
    faceOrient(1) = a(1) - 1_I4B
    faceOrient(2) = 1_INT8
  END IF

ELSE
  sorted_face(2) = localFaces0(3)
  sorted_face(3) = localFaces0(2)

  IF (PRESENT(faceOrient)) THEN
    faceOrient(1) = a(1) - 1_I4B
    faceOrient(2) = -1_INT8
  END IF

END IF

END PROCEDURE FaceShapeMetaData_Triangle

!----------------------------------------------------------------------------
!                                               GetFaceElemType_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Triangle1
INTEGER(I4B) :: faceElemType0, tFaceNodes0

! All three faces have the same type.
CALL GetFaceElemType_Triangle2(elemType=elemType, localFaceNumber=1_I4B, &
                               faceElemType=faceElemType0, &
                               tFaceNodes=tFaceNodes0)

IF (tFaceNodes0 .EQ. 0_I4B) RETURN

IF (PRESENT(faceElemType)) faceElemType(1:3) = faceElemType0
IF (PRESENT(tFaceNodes)) tFaceNodes(1:3) = tFaceNodes0

END PROCEDURE GetFaceElemType_Triangle1

!----------------------------------------------------------------------------
!                                                  GetFaceElemType_Triangle2
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Triangle2
INTEGER(I4B) :: elemType0

elemType0 = Input(default=TypeTriangleNameOpt%Triangle, option=elemType)

SELECT CASE (elemType0)

CASE (TypeTriangleNameOpt%Triangle3)
  faceElemType = TypeLineNameOpt%Line2
  tFaceNodes = 2_I4B

CASE (TypeTriangleNameOpt%Triangle6)
  faceElemType = TypeLineNameOpt%Line3
  tFaceNodes = 3_I4B

CASE (TypeTriangleNameOpt%Triangle9, TypeTriangleNameOpt%Triangle10)
  faceElemType = TypeLineNameOpt%Line4
  tFaceNodes = 4_I4B

CASE (TypeTriangleNameOpt%Triangle12, TypeTriangleNameOpt%Triangle15a)
  faceElemType = TypeLineNameOpt%Line5
  tFaceNodes = 5_I4B

CASE (TypeTriangleNameOpt%Triangle15b, TypeTriangleNameOpt%Triangle21a)
  faceElemType = TypeLineNameOpt%Line6
  tFaceNodes = 6_I4B

CASE (TypeTriangleNameOpt%Triangle18, TypeTriangleNameOpt%Triangle28)
  faceElemType = TypeLineNameOpt%Line7
  tFaceNodes = 7_I4B

CASE (TypeTriangleNameOpt%Triangle21b, TypeTriangleNameOpt%Triangle36)
  faceElemType = TypeLineNameOpt%Line8
  tFaceNodes = 8_I4B

CASE (TypeTriangleNameOpt%Triangle24, TypeTriangleNameOpt%Triangle45)
  faceElemType = TypeLineNameOpt%Line9
  tFaceNodes = 9_I4B

CASE (TypeTriangleNameOpt%Triangle27, TypeTriangleNameOpt%Triangle55)
  faceElemType = TypeLineNameOpt%Line10
  tFaceNodes = 10_I4B

CASE (TypeTriangleNameOpt%Triangle30, TypeTriangleNameOpt%Triangle66)
  faceElemType = TypeLineNameOpt%Line11
  tFaceNodes = 11_I4B

CASE DEFAULT
  faceElemType = 0_I4B
  tFaceNodes = 0_I4B

END SELECT
END PROCEDURE GetFaceElemType_Triangle2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
