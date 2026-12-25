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
USE ApproxUtility
USE ArangeUtility
USE BaseType, ONLY: QualityMeasure
USE Display_Method
USE InputUtility
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE MiscUtility, ONLY: Int2Str
USE ReallocateUtility
USE ReferenceElement_Method
USE ReferenceLine_Method, ONLY: ElementOrder_Line, ElementType_Line
USE StringUtility
USE Triangle_Method
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle, &
                                        LagrangeDOF_Triangle

! USE BaseMethod
IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                     ElementName_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Triangle
SELECT CASE (elemType)
CASE (Triangle3)
  ans = "Triangle3"
CASE (Triangle6)
  ans = "Triangle6"
CASE (Triangle9)
  ans = "Triangle9"
CASE (Triangle10)
  ans = "Triangle10"
CASE (Triangle12)
  ans = "Triangle12"
CASE (Triangle15a)
  ans = "Triangle15a"
CASE (Triangle15b)
  ans = "Triangle15b"
CASE (Triangle21)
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
CALL GetFaceConnectivity_Triangle(con=con,  &
  & opt = DEFAULT_OPT_TRIANGLE_EDGE_CON, order = order)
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
SELECT CASE (ElemType)
CASE (Triangle3)
  ans = 3
CASE (Triangle6)
  ans = 6
CASE (Triangle9)
  ans = 9
CASE (Triangle10)
  ans = 10
CASE (Triangle12)
  ans = 12
CASE (Triangle15a)
  ans = 15
CASE (Triangle15b)
  ans = 15
CASE (Triangle21)
  ans = 21
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Triangle

!----------------------------------------------------------------------------
!                                                     ElementOrder_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Triangle
SELECT CASE (ElemType)
CASE (Triangle3)
  ans = 1
CASE (Triangle6)
  ans = 2
CASE (Triangle9)
  ans = 3
CASE (Triangle10)
  ans = 3
CASE (Triangle12)
  ans = 4
CASE (Triangle15a)
  ans = 4
CASE (Triangle15b)
  ans = 5
CASE (Triangle21)
  ans = 5
CASE (Triangle18, Triangle28)
  ans = 6
CASE (Triangle21b, Triangle36)
  ans = 7
CASE (Triangle24, Triangle45)
  ans = 8
CASE (Triangle27, Triangle55)
  ans = 9
CASE (Triangle30, Triangle66)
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
  ans = Triangle3
CASE ("Triangle6")
  ans = Triangle6
CASE ("Triangle9")
  ans = Triangle9
CASE ("Triangle10")
  ans = Triangle10
CASE ("Triangle12")
  ans = Triangle12
CASE ("Triangle15a", "Triangle15")
  ans = Triangle15a
CASE ("Triangle15b")
  ans = Triangle15b
CASE ("Triangle21")
  ans = Triangle21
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

ans(1)%xij = InterpolationPoint_Line(  &
  & order = refelem%order, &
  & ipType = refelem%interpolationPointType, &
  & layout = "VEFC")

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
    ans(ii)%topology(jj) = Referencetopology( &
      & nptrs = topo%nptrs(jj:jj), name = Point)
  END DO

  ans(ii)%topology(tsize + 1) = Referencetopology( &
    & nptrs = topo%nptrs, name = topo%name)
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
CALL GetFaceConnectivity_Triangle(con=facecon,  &
  & opt = DEFAULT_OPT_TRIANGLE_EDGE_CON, order = order)
!! The edges are accordign to gmsh
!! [1,2], [2,3], [3,1]

DO ii = 1, 3

  ans(ii)%xiDimension = 1
  ans(ii)%order = order
  ans(ii)%name = ElementType_Line("Line"//tostring(order + 1))
  ans(ii)%interpolationPointType = Equidistance
  ans(ii)%xij = InterpolationPoint_Line(  &
    & order = ans(ii)%order, &
    & ipType = ans(ii)%interpolationPointType, &
    & layout = "VEFC")

  ans(ii)%nsd = nsd
  ans(ii)%entityCounts = [order + 1, 1, 0, 0]
  ALLOCATE (ans(ii)%topology(order + 2))

  DO jj = 1, order + 1
    ans(ii)%topology(jj) = Referencetopology(nptrs=facecon(jj:jj, ii),  &
      & name = Point)
  END DO

  ans(ii)%topology(order + 2) = Referencetopology(nptrs=facecon(:, ii), &
                                                  name=ans(ii)%name)

END DO

IF (ALLOCATED(facecon)) DEALLOCATE (facecon)

END PROCEDURE FacetElements_Triangle2

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE initiate_ref_Triangle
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
obj%name = Triangle3
obj%order = 1
obj%nsd = nsd

ALLOCATE (obj%topology(7))
obj%topology(1) = Referencetopology([1], Point)
obj%topology(2) = Referencetopology([2], Point)
obj%topology(3) = Referencetopology([3], Point)

CALL GetFaceConnectivity_Triangle(con=facecon,  &
  & opt = DEFAULT_OPT_TRIANGLE_EDGE_CON,  &
  & order = 1)

DO ii = 1, 3
  obj%topology(3 + ii) = Referencetopology(facecon(1:2, ii), Line2)
END DO

obj%topology(7) = Referencetopology([1, 2, 3], Triangle3)

obj%highorderElement => highorderElement_Triangle
END PROCEDURE initiate_ref_Triangle

!----------------------------------------------------------------------------
!                                                          ReferenceTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE reference_Triangle
CALL initiate_ref_triangle(obj=obj, nsd=nsd, xij=xij, domainName=domainName)
END PROCEDURE reference_Triangle

!----------------------------------------------------------------------------
!                                                          ReferenceTriangle
!----------------------------------------------------------------------------

MODULE PROCEDURE reference_Triangle_Pointer
ALLOCATE (obj)
CALL initiate_ref_triangle(obj=obj, nsd=nsd, xij=xij, domainName=domainName)
END PROCEDURE reference_Triangle_Pointer

!----------------------------------------------------------------------------
!                                                           LagrangeElement
!----------------------------------------------------------------------------

MODULE PROCEDURE HighorderElement_Triangle
INTEGER(I4B) :: linetype, ii, nns
INTEGER(I4B), ALLOCATABLE :: facecon(:, :)

CALL DEALLOCATE (obj)

obj%xij = InterpolationPoint_Triangle( &
  & xij = refelem%xij(:, 1:3), &
  & order = order, &
  & ipType = ipType, &
  & layout = "VEFC")

obj%domainName = refelem%domainName
obj%nsd = refelem%nsd
obj%highOrderElement => refelem%highOrderElement
obj%order = order
obj%interpolationPointType = ipType
obj%xidimension = refelem%xidimension
nns = LagrangeDOF_Triangle(order=order)
obj%name = ElementType_Triangle("Triangle"//Int2Str(nns))
obj%entityCounts = TotalEntities_Triangle(obj%name)
ii = SUM(obj%entityCounts)
CALL RefTopoReallocate(obj%topology, ii)

DO ii = 1, obj%entityCounts(1)
  obj%topology(ii) = ReferenceTopology([ii], Point)
END DO

CALL Reallocate(facecon, order + 1, obj%entityCounts(2))
CALL GetFaceConnectivity_Triangle(con=facecon,  &
  & opt = DEFAULT_OPT_TRIANGLE_EDGE_CON, order = order)

linetype = ElementType_Line("Line"//Int2Str(order + 1))
ii = obj%entityCounts(1)
obj%topology(ii + 1) = ReferenceTopology(facecon(:, 1), linetype)
obj%topology(ii + 2) = ReferenceTopology(facecon(:, 2), linetype)
obj%topology(ii + 3) = ReferenceTopology(facecon(:, 3), linetype)

ii = ii + obj%entityCounts(2)
obj%topology(ii + 1) = ReferenceTopology(arange(1_I4B, nns), obj%name)

IF (ALLOCATED(facecon)) DEALLOCATE (facecon)
END PROCEDURE HighorderElement_Triangle

!----------------------------------------------------------------------------
!                                                            MeasureSimplex
!----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Triangle
ans = triangle_area(refelem, xij)
END PROCEDURE Measure_Simplex_Triangle

!----------------------------------------------------------------------------
!                                                           Triangle_Angles
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_angles
SELECT CASE (refelem%nsd)
CASE (2)
  ans = triangle_angles_2d(xij(1:2, 1:3))
CASE (3)
  ans = triangle_angles_3d(xij(1:3, 1:3))
END SELECT
END PROCEDURE triangle_angles

!----------------------------------------------------------------------------
!                                                             Triangle_Area
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_area
SELECT CASE (refelem%nsd)
CASE (2)
  ans = triangle_area_2d(xij(1:2, 1:3))
CASE (3)
  ans = TRIANGLE_AREA_3D(xij(1:3, 1:3))
END SELECT
END PROCEDURE triangle_area

!----------------------------------------------------------------------------
!                                                        Triangle_ArealVector
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_ArealVector
SELECT CASE (refelem%nsd)
CASE (2)
  ans(1:2) = 0.0_DFP
  ans(3) = triangle_area_2d(xij(1:2, 1:3))
CASE (3)
  ans = triangle_area_vector_3d(xij(1:3, 1:3))
END SELECT
END PROCEDURE triangle_ArealVector

!----------------------------------------------------------------------------
!                                                       Triangle_Barycentric
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_barycentric
REAL(DFP) :: e1(3), e2(3), r(3), normal(3), nn

IF (refelem%nsd .EQ. 3) THEN
  e1 = xij(1:3, 2) - xij(1:3, 1)
  e2 = xij(1:3, 3) - xij(1:3, 1)
  r = x(1:3) - xij(1:3, 1)
  normal = Cross(e1, e2)
  nn = DOT_PRODUCT(normal, normal)
  ans = 0.0_DFP
  IF (nn .GT. 0.0_DFP) THEN
    ans(2) = DOT_PRODUCT(Cross(r, e2), normal) / nn
    ans(3) = DOT_PRODUCT(Cross(e1, r), normal) / nn
    ans(1) = 1.0_DFP - ans(2) - ans(3)
  END IF
ELSE
  ans = triangle_barycentric_2d(xij(1:2, 1:3), x(1:2))
END IF

CONTAINS

PURE FUNCTION Cross(a, b) RESULT(c)
  REAL(DFP), INTENT(IN) :: a(3), b(3)
  REAL(DFP) :: c(3)

  c(1) = a(2) * b(3) - a(3) * b(2)
  c(2) = a(3) * b(1) - a(1) * b(3)
  c(3) = a(1) * b(2) - a(2) * b(1)
END FUNCTION Cross

END PROCEDURE triangle_barycentric

!----------------------------------------------------------------------------
!                                                         Triangle_Centroid
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_centroid
IF (refelem%nsd .EQ. 2) THEN
  Ans(3) = 0.0_DFP
  ans(1:2) = triangle_centroid_2d(xij)
ELSE
  ans = triangle_centroid_3d(xij)
END IF
END PROCEDURE triangle_centroid

!----------------------------------------------------------------------------
!                                                      triangle_circumcentre
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_circumcentre
IF (refelem%nsd .EQ. 2) THEN
  Ans(3) = 0.0_DFP
  ans(1:2) = triangle_circumcenter_2d(xij)
ELSE
  ans = triangle_circumcenter(3_I4B, xij)
END IF
END PROCEDURE triangle_circumcentre

!----------------------------------------------------------------------------
!                                                      triangle_circumcircle
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_circumcircle
IF (refelem%nsd .EQ. 3) THEN
  ans(1) = CircumRadius(refelem=refelem, xij=xij)
  ans(2:4) = 0.0_DFP
  IF (ans(1) .GT. 0.0_DFP) THEN
    ans(2:4) = CircumCenter(refelem=refelem, xij=xij)
  END IF
ELSE
  ans(4) = 0.0_DFP
  CALL triangle_circumcircle_2d(xij, ans(1), ans(2:3))
END IF
END PROCEDURE triangle_circumcircle

!----------------------------------------------------------------------------
!                                                     triangle_circumradius
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_circumradius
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
END PROCEDURE triangle_circumradius

!----------------------------------------------------------------------------
!                                                   triangle_contains_line
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_contains_line
IF (parametricLine) THEN
  CALL triangle_contains_line_par_3d(xij, x1, x2, &
    & inside, xint)
ELSE
  CALL triangle_contains_line_exp_3d(xij, x1, x2, &
    & inside, xint)
END IF
END PROCEDURE triangle_contains_line

!----------------------------------------------------------------------------
!                                                    triangle_contains_point
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_contains_point
REAL(DFP), PARAMETER :: tol = SQRT(EPSILON(1.0_DFP))
REAL(DFP) :: xi(3), height, e1(2), e2(2), r(2), det

IF (refelem%nsd .EQ. 3) THEN
  xi = Barycentric(refelem=refelem, xij=xij, x=x)
  ! distance between x and the plane of the triangle
  height = NORM2(x(1:3) - MATMUL(xij(1:3, 1:3), xi))
  ! the sum of xi is 0 if the area of the triangle is zero
  ans = SUM(xi) .GT. 0.5_DFP .AND. ALL(xi .GE. -tol) .AND. &
        height .LE. tol * MAXVAL(EdgeLength(refelem=refelem, xij=xij))
ELSE
  e1 = xij(1:2, 2) - xij(1:2, 1)
  e2 = xij(1:2, 3) - xij(1:2, 1)
  r = x(1:2) - xij(1:2, 1)
  ! twice the signed area of the triangle
  det = e1(1) * e2(2) - e1(2) * e2(1)
  ans = .FALSE.
  IF (ABS(det) .GT. 0.0_DFP) THEN
    xi(2) = (r(1) * e2(2) - r(2) * e2(1)) / det
    xi(3) = (e1(1) * r(2) - e1(2) * r(1)) / det
    xi(1) = 1.0_DFP - xi(2) - xi(3)
    ans = ALL(xi .GE. -tol)
  END IF
END IF
END PROCEDURE triangle_contains_point

!----------------------------------------------------------------------------
!                                                         triangle_diameter
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_diameter
REAL(DFP) :: rvar(3)

IF (refelem%nsd .EQ. 3) THEN
  rvar = EdgeLength(refelem=refelem, xij=xij)
  IF (2.0_DFP * MAXVAL(rvar)**2 .GE. SUM(rvar**2)) THEN
    ! right or obtuse triangle, or a triangle with zero area
    ans = MAXVAL(rvar)
  ELSE
    ans = 2.0_DFP * CircumRadius(refelem=refelem, xij=xij)
  END IF
ELSE
  ans = triangle_diameter_2d(xij(1:2, 1:3))
END IF
END PROCEDURE triangle_diameter

!----------------------------------------------------------------------------
!                                                       triangle_edge_length
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_edge_length
IF (refelem%nsd .EQ. 3) THEN
  ans(1) = NORM2(xij(1:3, 2) - xij(1:3, 1))
  ans(2) = NORM2(xij(1:3, 3) - xij(1:3, 2))
  ans(3) = NORM2(xij(1:3, 1) - xij(1:3, 3))
ELSE
  ans = triangle_edge_length_2d(xij(1:2, 1:3))
END IF
END PROCEDURE triangle_edge_length

!----------------------------------------------------------------------------
!                                                        triangle_incenter
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_incenter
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
END PROCEDURE triangle_incenter

!----------------------------------------------------------------------------
!                                                         triangle_incircle
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_incircle
IF (refelem%nsd .EQ. 3) THEN
  ans(1) = Inradius(refelem=refelem, xij=xij)
  ans(2:4) = Incenter(refelem=refelem, xij=xij)
ELSE
  ans(4) = 0.0_DFP
  CALL triangle_incircle_2d(xij(1:2, 1:3), ans(1), ans(2:3))
END IF
END PROCEDURE triangle_incircle

!----------------------------------------------------------------------------
!                                                          triangle_inradius
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_inradius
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
END PROCEDURE triangle_inradius

!----------------------------------------------------------------------------
!                                                      triangle_orthocenter
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_orthocenter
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
END PROCEDURE triangle_orthocenter

!----------------------------------------------------------------------------
!                                                       triangle_point_dist
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_point_dist
SELECT CASE (refelem%nsd)
CASE (2)
  ans = triangle_point_dist_2d(xij(1:2, 1:3), x(1:2))
CASE (3)
  ans = triangle_point_dist_3d(xij(1:3, 1:3), x(1:3))
END SELECT
END PROCEDURE triangle_point_dist

!----------------------------------------------------------------------------
!                                                     triangle_nearest_point
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_get_nearest_point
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
END PROCEDURE triangle_get_nearest_point

!----------------------------------------------------------------------------
!                                                      triangle_random_point
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_random_point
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
END PROCEDURE triangle_random_point

!----------------------------------------------------------------------------
!                                                          triangle_quality
!----------------------------------------------------------------------------

MODULE PROCEDURE triangle_quality
REAL(DFP) :: rvar(3)

SELECT CASE (measure)

CASE (QualityMeasure%area)
  Ans = Area(refelem=refelem, xij=xij)

CASE (QualityMeasure%maxangle)
  Ans = MAXVAL(Angles(refelem=refelem, xij=xij))

CASE (QualityMeasure%minangle)
  Ans = MINVAL(Angles(refelem=refelem, xij=xij))

CASE (QualityMeasure%angleratio)
  Ans = 3.0_DFP * MINVAL(Angles(refelem=refelem, xij=xij)) / Pi

CASE (QualityMeasure%radiusRatio)
  Ans = 2.0_DFP * InRadius(refelem=refelem, xij=xij) &
    & /CircumRadius(refelem=refelem, xij=xij)

CASE (QualityMeasure%edgeRatio)
  rvar = EdgeLength(refelem=refelem, xij=xij)
  Ans = MINVAL(rvar) / MAXVAL(rvar)

CASE (QualityMeasure%aspectRatio)
  rvar = EdgeLength(refelem=refelem, xij=xij)
  Ans = MAXVAL(rvar) * SUM(rvar) &
    & /(4.0_DFP * SQRT(3.0_DFP) * area(refelem=refelem, xij=xij))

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
END PROCEDURE triangle_quality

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
INTEGER(I4B) :: opt0, order0, ii, jj, iface

opt0 = Input(default=1_I4B, option=opt)
order0 = Input(default=1_I4B, option=order)
jj = 3

IF (PRESENT(ncol)) ncol = 3
IF (PRESENT(nrow)) nrow = 1 + order0

SELECT CASE (opt0)
CASE (1_I4B)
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

CASE (2_I4B)
  !! For Lagrangian polynomial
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
END SELECT

END PROCEDURE GetEdgeConnectivity_Triangle

!----------------------------------------------------------------------------
!                                               GetFaceConnectivity_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Triangle
CALL GetEdgeconnectivity_Triangle(con=con, opt=2_I4B, order=order, &
                                  nrow=nrow, ncol=ncol)
END PROCEDURE GetFaceConnectivity_Triangle

!----------------------------------------------------------------------------
!                                                         RefTriangleCoord
!----------------------------------------------------------------------------

MODULE PROCEDURE RefTriangleCoord
CHARACTER(1) :: astr

astr = reftriangle(1:1)

SELECT CASE (astr)
CASE ("B", "b")
  ans(1:2, 1) = [-1.0_DFP, -1.0_DFP]
  ans(1:2, 2) = [1.0_DFP, -1.0_DFP]
  ans(1:2, 3) = [-1.0_DFP, 1.0_DFP]

CASE ("U", "u")
  ans(1:2, 1) = [0.0_DFP, 0.0_DFP]
  ans(1:2, 2) = [1.0_DFP, 0.0_DFP]
  ans(1:2, 3) = [0.0_DFP, 1.0_DFP]
END SELECT
END PROCEDURE RefTriangleCoord

!----------------------------------------------------------------------------
!                                               FaceShapeMetaData_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FaceShapeMetaData_Triangle
INTEGER(I4B), PARAMETER :: HelpFaceData_Triangle(2, 3) =  &
  & RESHAPE([ &
    & 2, 3, &
    & 3, 1, &
    & 1, 2  &
  & ], [2, 3])

INTEGER(I4B) :: a(3), localFaces0(3)

a(1) = MINLOC(face, 1)
a(2) = HelpFaceData_Triangle(1, a(1)) !b
a(3) = HelpFaceData_Triangle(2, a(1)) !c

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

elemType0 = Input(default=Triangle, option=elemType)

SELECT CASE (elemType0)

CASE (Triangle3)
  faceElemType = Line2
  tFaceNodes = 2_I4B

CASE (Triangle6)
  faceElemType = Line3
  tFaceNodes = 3_I4B

CASE (Triangle9, Triangle10)
  faceElemType = Line4
  tFaceNodes = 4_I4B

CASE (Triangle12, Triangle15a)
  faceElemType = Line5
  tFaceNodes = 5_I4B

CASE (Triangle15b, Triangle21a)
  faceElemType = Line6
  tFaceNodes = 6_I4B

CASE (Triangle18, Triangle28)
  faceElemType = Line7
  tFaceNodes = 7_I4B

CASE (Triangle21b, Triangle36)
  faceElemType = Line8
  tFaceNodes = 8_I4B

CASE (Triangle24, Triangle45)
  faceElemType = Line9
  tFaceNodes = 9_I4B

CASE (Triangle27, Triangle55)
  faceElemType = Line10
  tFaceNodes = 10_I4B

CASE (Triangle30, Triangle66)
  faceElemType = Line11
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
