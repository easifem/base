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
! summary: This submodule contains method for [[ReferenceQuadrangle_]]

SUBMODULE(ReferenceQuadrangle_Method) Methods
USE AppendUtility, ONLY: OPERATOR(.append.)
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE ArangeUtility, ONLY: Arange
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeQuadrangleNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE Display_Method, ONLY: ToString
USE GlobalData, ONLY: INT8
USE GlobalData, ONLY: Pi
USE InputUtility, ONLY: Input
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE MiscUtility, ONLY: Int2Str
USE ProductUtility, ONLY: VectorProduct
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle
USE QuadrangleInterpolationUtility, ONLY: LagrangeDOF_Quadrangle
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: ReferenceElement_Initiate => Initiate
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceLine_Method, ONLY: ElementOrder_Line
USE ReferenceLine_Method, ONLY: ElementType_Line
USE ReferenceLine_Method, ONLY: ElementTypeFromOrder_Line
USE ReferenceTriangle_Method, ONLY: Contains_Point_Triangle
USE ReferenceTriangle_Method, ONLY: TriangleArea2D => Area2D_Triangle
USE StringUtility, ONLY: UpperCase

IMPLICIT NONE
CONTAINS

!----------------------------------------------------------------------------
!                                                     ElementName_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Quadrangle
SELECT CASE (elemType)
CASE (TypeQuadrangleNameOpt%Quadrangle)
  ans = "Quadrangle4"
CASE (TypeQuadrangleNameOpt%Quadrangle8)
  ans = "Quadrangle8"
CASE (TypeQuadrangleNameOpt%Quadrangle9)
  ans = "Quadrangle9"
CASE (TypeQuadrangleNameOpt%Quadrangle16)
  ans = "Quadrangle16"
CASE (TypeQuadrangleNameOpt%Quadrangle25)
  ans = "Quadrangle25"
CASE (TypeQuadrangleNameOpt%Quadrangle36)
  ans = "Quadrangle36"
CASE (TypeQuadrangleNameOpt%Quadrangle49)
  ans = "Quadrangle49"
CASE (TypeQuadrangleNameOpt%Quadrangle64)
  ans = "Quadrangle64"
CASE (TypeQuadrangleNameOpt%Quadrangle81)
  ans = "Quadrangle81"
CASE (TypeQuadrangleNameOpt%Quadrangle100)
  ans = "Quadrangle100"
CASE (TypeQuadrangleNameOpt%Quadrangle121)
  ans = "Quadrangle121"
CASE DEFAULT
  ans = ""
END SELECT
END PROCEDURE ElementName_Quadrangle

!----------------------------------------------------------------------------
!                                                   FacetTopology_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetTopology_Quadrangle
INTEGER(I4B) :: order, ii, lineType
INTEGER(I4B), ALLOCATABLE :: con(:, :)

order = ElementOrder_Quadrangle(elemType)
CALL Reallocate(con, order + 1, 4)
CALL GetFaceConnectivity_Quadrangle(con=con, order=order)
lineType = ElementType_Line("Line"//Int2Str(order + 1))

DO ii = 1, 4
  ans(ii)%nptrs = nptrs(con(:, ii))
  ans(ii)%xiDimension = 1
  ans(ii)%name = lineType
END DO

IF (ALLOCATED(con)) DEALLOCATE (con)

END PROCEDURE FacetTopology_Quadrangle

!----------------------------------------------------------------------------
!                                                   TotalEntities_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalEntities_Quadrangle
ans(2:4) = [4, 1, 0]
ans(1) = TotalNodesInElement_Quadrangle(elemType)
END PROCEDURE TotalEntities_Quadrangle

!----------------------------------------------------------------------------
!                                             TotalNodesInElement_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalNodesInElement_Quadrangle
SELECT CASE (elemType)
CASE (TypeQuadrangleNameOpt%Quadrangle)
  ans = 4
CASE (TypeQuadrangleNameOpt%Quadrangle8)
  ans = 8
CASE (TypeQuadrangleNameOpt%Quadrangle9)
  ans = 9
CASE (TypeQuadrangleNameOpt%Quadrangle16)
  ans = 16
CASE (TypeQuadrangleNameOpt%Quadrangle25)
  ans = 25
CASE (TypeQuadrangleNameOpt%Quadrangle36)
  ans = 36
CASE (TypeQuadrangleNameOpt%Quadrangle49)
  ans = 49
CASE (TypeQuadrangleNameOpt%Quadrangle64)
  ans = 64
CASE (TypeQuadrangleNameOpt%Quadrangle81)
  ans = 81
CASE (TypeQuadrangleNameOpt%Quadrangle100)
  ans = 100
CASE (TypeQuadrangleNameOpt%Quadrangle121)
  ans = 121
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Quadrangle

!----------------------------------------------------------------------------
!                                                    ElementOrder_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Quadrangle
SELECT CASE (elemType)
CASE (TypeQuadrangleNameOpt%Quadrangle)
  ans = 1
CASE (TypeQuadrangleNameOpt%Quadrangle8)
  ans = 2
CASE (TypeQuadrangleNameOpt%Quadrangle9)
  ans = 2
CASE (TypeQuadrangleNameOpt%Quadrangle16)
  ans = 3
CASE (TypeQuadrangleNameOpt%Quadrangle25)
  ans = 4
CASE (TypeQuadrangleNameOpt%Quadrangle36)
  ans = 5
CASE (TypeQuadrangleNameOpt%Quadrangle49)
  ans = 6
CASE (TypeQuadrangleNameOpt%Quadrangle64)
  ans = 7
CASE (TypeQuadrangleNameOpt%Quadrangle81)
  ans = 8
CASE (TypeQuadrangleNameOpt%Quadrangle100)
  ans = 9
CASE (TypeQuadrangleNameOpt%Quadrangle121)
  ans = 10
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementOrder_Quadrangle

!----------------------------------------------------------------------------
!                                                     ElementType_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementType_Quadrangle
SELECT CASE (elemName)
CASE ("Quadrangle4", "Quadrangle")
  ans = TypeQuadrangleNameOpt%Quadrangle
CASE ("Quadrangle8")
  ans = TypeQuadrangleNameOpt%Quadrangle8
CASE ("Quadrangle9")
  ans = TypeQuadrangleNameOpt%Quadrangle9
CASE ("Quadrangle16")
  ans = TypeQuadrangleNameOpt%Quadrangle16
CASE ("Quadrangle25")
  ans = TypeQuadrangleNameOpt%Quadrangle25
CASE ("Quadrangle36")
  ans = TypeQuadrangleNameOpt%Quadrangle36
CASE ("Quadrangle49")
  ans = TypeQuadrangleNameOpt%Quadrangle49
CASE ("Quadrangle64")
  ans = TypeQuadrangleNameOpt%Quadrangle64
CASE ("Quadrangle81")
  ans = TypeQuadrangleNameOpt%Quadrangle81
CASE ("Quadrangle100")
  ans = TypeQuadrangleNameOpt%Quadrangle100
CASE ("Quadrangle121")
  ans = TypeQuadrangleNameOpt%Quadrangle121
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Quadrangle

!----------------------------------------------------------------------------
!                                                   FacetElements_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Quadrangle1
INTEGER(I4B) :: ii, istart, tsize, jj
TYPE(Referencetopology_) :: topo

istart = refelem%entityCounts(1)

ans(1)%xij = InterpolationPoint_Line( &
             order=refelem%order, &
             ipType=refelem%interpolationPointType, &
             layout="VEFC")

ans(1)%interpolationPointType = refelem%interpolationPointType
ans(1)%nsd = refelem%nsd
DO ii = 2, 4
  ans(ii)%xij = ans(1)%xij
  ans(ii)%interpolationPointType = ans(1)%interpolationPointType
  ans(ii)%nsd = ans(1)%nsd
END DO

DO ii = 1, 4
  topo = refelem%topology(istart + ii)
  tsize = SIZE(topo%nptrs)
  ans(ii)%xiDimension = topo%xiDimension
  ans(ii)%name = topo%name
  ans(ii)%order = ElementOrder_Line(elemType=topo%name)
  ans(ii)%entityCounts = [tsize, 1, 0, 0]

  ALLOCATE (ans(ii)%topology(tsize + 1))

  DO jj = 1, tsize
    ans(ii)%topology(jj) = Referencetopology( &
                           nptrs=topo%nptrs(jj:jj), &
                           name=TypeElemNameOpt%Point)
  END DO

  ans(ii)%topology(tsize + 1) = Referencetopology( &
    & nptrs = topo%nptrs, name = topo%name)
END DO

CALL DEALLOCATE (topo)

END PROCEDURE FacetElements_Quadrangle1

!----------------------------------------------------------------------------
!                                                   FacetElements_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Quadrangle2
INTEGER(I4B) :: ii, jj, order
INTEGER(I4B), ALLOCATABLE :: edgeCon(:, :)

order = ElementOrder_Quadrangle(elemType)
CALL Reallocate(edgeCon, order + 1, 4)
CALL GetFaceConnectivity_Quadrangle(con=edgeCon, order=order)
!! The edges are accordign to gmsh
!! [1,2], [2,3], [3,4], [4,1]

DO ii = 1, 4

  ans(ii)%xiDimension = 1
  ans(ii)%order = order
  ans(ii)%name = ElementType_Line("Line"//tostring(order + 1))
  ans(ii)%interpolationPointType = TypeInterpolationOpt%Equidistance
  ans(ii)%xij = InterpolationPoint_Line( &
                order=order, ipType=TypeInterpolationOpt%Equidistance, &
                layout="VEFC")

  ans(ii)%nsd = nsd
  ans(ii)%entityCounts = [order + 1, 1, 0, 0]
  ALLOCATE (ans(ii)%topology(order + 2))

  DO jj = 1, order + 1
    ans(ii)%topology(jj) = Referencetopology(nptrs=edgeCon(jj:jj, ii), &
                                             name=TypeElemNameOpt%Point)
  END DO

  ans(ii)%topology(order + 2) = Referencetopology( &
                                nptrs=edgeCon(1:order + 1, ii), &
                                name=ans(ii)%name)

END DO

IF (ALLOCATED(edgeCon)) DEALLOCATE (edgeCon)

END PROCEDURE FacetElements_Quadrangle2

!----------------------------------------------------------------------------
!                                            ElementTypeFromOrder_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementTypeFromOrder_Quadrangle
SELECT CASE (order)
CASE (1)
  ans = TypeQuadrangleNameOpt%Quadrangle
CASE (2)
  ans = TypeQuadrangleNameOpt%Quadrangle9
CASE (3)
  ans = TypeQuadrangleNameOpt%Quadrangle16
CASE (4)
  ans = TypeQuadrangleNameOpt%Quadrangle25
CASE (5)
  ans = TypeQuadrangleNameOpt%Quadrangle36
CASE (6)
  ans = TypeQuadrangleNameOpt%Quadrangle49
CASE (7)
  ans = TypeQuadrangleNameOpt%Quadrangle64
CASE (8)
  ans = TypeQuadrangleNameOpt%Quadrangle81
CASE (9)
  ans = TypeQuadrangleNameOpt%Quadrangle100
CASE (10)
  ans = TypeQuadrangleNameOpt%Quadrangle121
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementTypeFromOrder_Quadrangle

!----------------------------------------------------------------------------
!                                                                  Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate_Ref_Quadrangle
REAL(DFP) :: unit_xij(2, 4), biunit_xij(2, 4)
CALL DEALLOCATE (obj)

unit_xij = RefCoord_Quadrangle("UNIT")
biunit_xij = RefCoord_Quadrangle("BIUNIT")

IF (PRESENT(xij)) THEN
  obj%xij = xij(1:2, 1:4)
  IF (ALL(obj%xij(1:2, 1:4) .approxeq. unit_xij)) THEN
    obj%domainName = "UNIT"
  ELSE IF (ALL(obj%xij(1:2, 1:4) .approxeq. biunit_xij)) THEN
    obj%domainName = "BIUNIT"
  ELSE
    obj%domainName = "GENERAL"
  END IF

ELSE

  ! Any name other than UNIT gives the biunit quadrangle, so that obj%xij
  ! is always set. The routine is PURE, it cannot raise an error.
  obj%domainName = "BIUNIT"
  obj%xij = biunit_xij

  IF (PRESENT(domainName)) THEN
    IF (UpperCase(domainName) .EQ. "UNIT") THEN
      obj%domainName = "UNIT"
      obj%xij = unit_xij
    END IF
  END IF

END IF

obj%entityCounts = [4, 4, 1, 0]
obj%xidimension = 2
obj%name = TypeElemNameOpt%Quadrangle
obj%order = 1
obj%NSD = NSD
ALLOCATE (obj%topology(9))
obj%topology(1) = ReferenceTopology([1], TypeElemNameOpt%Point)
obj%topology(2) = ReferenceTopology([2], TypeElemNameOpt%Point)
obj%topology(3) = ReferenceTopology([3], TypeElemNameOpt%Point)
obj%topology(4) = ReferenceTopology([4], TypeElemNameOpt%Point)
obj%topology(5) = ReferenceTopology([1, 2], TypeElemNameOpt%Line)
obj%topology(6) = ReferenceTopology([2, 3], TypeElemNameOpt%Line)
obj%topology(7) = ReferenceTopology([3, 4], TypeElemNameOpt%Line)
obj%topology(8) = ReferenceTopology([4, 1], TypeElemNameOpt%Line)
obj%topology(9) = ReferenceTopology([1, 2, 3, 4], TypeElemNameOpt%Quadrangle)
obj%highorderElement => HighOrderElement_Quadrangle
END PROCEDURE Initiate_Ref_Quadrangle

!----------------------------------------------------------------------------
!                                                       ReferenceQuadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Quadrangle
CALL Initiate_Ref_Quadrangle(obj=obj, nsd=NSD, xij=xij, domainName=domainName)
END PROCEDURE Reference_Quadrangle

!----------------------------------------------------------------------------
!                                               ReferenceQuadrangle_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Quadrangle_Pointer
ALLOCATE (obj)
CALL Initiate_Ref_Quadrangle(obj=obj, nsd=NSD, xij=xij, domainName=domainName)
END PROCEDURE Reference_Quadrangle_Pointer

!----------------------------------------------------------------------------
!                                                            LagrangeElement
!----------------------------------------------------------------------------

MODULE PROCEDURE HighOrderElement_Quadrangle
INTEGER(I4B) :: NNS, I
INTEGER(I4B), ALLOCATABLE :: aintvec(:)

CALL DEALLOCATE (obj)
SELECT CASE (order)
CASE (1)
  CALL ReferenceElement_Initiate(obj=obj, Anotherobj=refelem)
CASE DEFAULT
  obj%xij = InterpolationPoint_Quadrangle(xij=refelem%xij, order=order, &
                                          ipType=ipType, layout="VEFC")
  obj%domainName = refelem%domainName
  NNS = LagrangeDOF_Quadrangle(order=order)
  obj%entityCounts = [NNS, 4, 1, 0]
  obj%xidimension = 2
  obj%name = ElementTypeFromOrder_Quadrangle(order=order)
  obj%order = order
  obj%NSD = refelem%NSD
  ALLOCATE (obj%topology(SUM(obj%entityCounts)))
  DO I = 1, NNS
    obj%topology(I) = ReferenceTopology([I], TypeElemNameOpt%Point)
  END DO
  aintvec = [1, 2] .append. arange(5_I4B, 3_I4B + order)
  obj%topology(NNS + 1) = ReferenceTopology( &
                          aintvec, ElementTypeFromOrder_Line(order=order))

  aintvec = [2, 3] .append. arange( &
                                  & 3_I4B + order + 1, &
                                  & 3_I4B + order + order - 1_I4B)
  obj%topology(NNS + 2) = ReferenceTopology( &
                          aintvec, ElementTypeFromOrder_Line(order=order))

  aintvec = [3, 4] .append. arange(&
                                  & 2_I4B + 2_I4B * order + 1, &
                                  & 2_I4B + 2_I4B * order + order - 1_I4B)
  obj%topology(NNS + 3) = ReferenceTopology( &
                          aintvec, ElementTypeFromOrder_Line(order=order))

  aintvec = [4, 1] .append. arange( &
                            & 1_I4B + 3_I4B * order + 1,  &
                            & 1_I4B + 3_I4B * order + order - 1_I4B)
  obj%topology(NNS + 4) = ReferenceTopology( &
                          aintvec, ElementTypeFromOrder_Line(order=order))

  obj%topology(NNS + 5) = ReferenceTopology( &
                            & arange(1_I4B, NNS, 1_I4B), obj%name)
  obj%highOrderElement => refelem%highOrderElement
  obj%interpolationPointType = ipType
END SELECT
END PROCEDURE HighOrderElement_Quadrangle

!----------------------------------------------------------------------------
!                                                              MeasureSimplex
!----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Quadrangle
IF (refelem%NSD .EQ. 2) THEN
  CALL Area2D_Quadrangle(xij(1:2, 1:4), Ans)
ELSE
  CALL Area3D_Quadrangle(xij(1:3, 1:4), Ans)
END IF
END PROCEDURE Measure_Simplex_Quadrangle

!----------------------------------------------------------------------------
!                                                         Quality_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Quality_Quadrangle
INTEGER(I4B) :: nsd, k, kn, kp
REAL(DFP) :: x(3, 4), a(3), b(3), n(3), la, lb, nn, areal
REAL(DFP) :: elen(4), sj(4), ang(4)

ans = 0.0_DFP

nsd = MIN(refelem%nsd, 3_I4B)
x = 0.0_DFP
x(1:nsd, 1:4) = xij(1:nsd, 1:4)

! Normal of the quadrangle: +z in 2D, the cross product of the
! diagonals in 3D
n = [0.0_DFP, 0.0_DFP, 1.0_DFP]
IF (nsd .EQ. 3) THEN
  a = Cross(x(:, 3) - x(:, 1), x(:, 4) - x(:, 2))
  nn = NORM2(a)
  IF (nn .GT. 0.0_DFP) n = a / nn
END IF

! At vertex k: a goes to the next vertex and b to the previous one
DO k = 1, 4
  kn = MOD(k, 4) + 1
  kp = MOD(k + 2, 4) + 1
  a = x(:, kn) - x(:, k)
  b = x(:, kp) - x(:, k)
  la = NORM2(a)
  lb = NORM2(b)
  elen(k) = la
  IF (la * lb .GT. 0.0_DFP) THEN
    sj(k) = DOT_PRODUCT(Cross(a, b), n) / (la * lb)
    ang(k) = ACOS(MAX(-1.0_DFP, MIN(1.0_DFP, &
                                    DOT_PRODUCT(a, b) / (la * lb))))
    IF (sj(k) .LT. 0.0_DFP) ang(k) = 2.0_DFP * Pi - ang(k)
  ELSE
    sj(k) = 0.0_DFP
    ang(k) = 0.0_DFP
  END IF
END DO

SELECT CASE (measure)
CASE (QualityMeasure%area)
  ans = Measure_Simplex_Quadrangle(refelem, xij)

CASE (QualityMeasure%maxAngle)
  ans = MAXVAL(ang)

CASE (QualityMeasure%minAngle)
  ans = MINVAL(ang)

CASE (QualityMeasure%AngleRatio)
  ans = 2.0_DFP * MINVAL(ang) / Pi

CASE (QualityMeasure%EdgeRatio)
  IF (MAXVAL(elen) .GT. 0.0_DFP) ans = MINVAL(elen) / MAXVAL(elen)

CASE (QualityMeasure%AspectRatio)
  areal = ABS(Measure_Simplex_Quadrangle(refelem, xij))
  IF (areal .GT. 0.0_DFP) THEN
    ans = MAXVAL(elen) * SUM(elen) / (4.0_DFP * areal)
  ELSE
    ans = HUGE(ans)
  END IF

CASE (QualityMeasure%ScaledJacobian)
  ans = MINVAL(sj)

CASE DEFAULT
  ! RadiusRatio and unknown measures are not defined for a quadrangle
  ans = 0.0_DFP

END SELECT

CONTAINS

PURE FUNCTION Cross(u, v) RESULT(w)
  REAL(DFP), INTENT(IN) :: u(3), v(3)
  REAL(DFP) :: w(3)
  w(1) = u(2) * v(3) - u(3) * v(2)
  w(2) = u(3) * v(1) - u(1) * v(3)
  w(3) = u(1) * v(2) - u(2) * v(1)
END FUNCTION Cross

END PROCEDURE Quality_Quadrangle

!----------------------------------------------------------------------------
!                                                          Area3D_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Area3D_Quadrangle
REAL(DFP) :: p(3, 4)
! Define a parallelogram by averaging consecutive vertices.
p(1:3, 1:3) = (q(1:3, 1:3) + q(1:3, 2:4)) / 2.0_DFP
p(1:3, 4) = (q(1:3, 4) + q(1:3, 1)) / 2.0_DFP
!  Compute the area.
CALL PARALLELOGRAMAREA3D(p, ans)
! The quadrilateral's area is twice that of the parallelogram.
ans = 2.0_DFP * ans
END PROCEDURE Area3D_Quadrangle

!----------------------------------------------------------------------------
!                                                          Area2D_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Area2D_Quadrangle
INTEGER(I4B), PARAMETER :: dim_num = 2
REAL(DFP) :: area_triangle
REAL(DFP) :: t(dim_num, 3)
ans = 0.0_DFP
t(1:dim_num, 1:3) = RESHAPE( &
  & [q(1:2, 1), q(1:2, 2), q(1:2, 3)], &
  & [dim_num, 3] &
  & )
CALL TriangleArea2D(t, area_triangle)
ans = ans + area_triangle
t(1:dim_num, 1:3) = RESHAPE( &
  & [q(1:2, 3), q(1:2, 4), q(1:2, 1)],  &
  & [dim_num, 3])
CALL TriangleArea2D(t, area_triangle)
ans = ans + area_triangle
END PROCEDURE Area2D_Quadrangle

!----------------------------------------------------------------------------
!                                                  Contains_Point_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains_Point_Quadrangle
REAL(DFP) :: vert(3, 4), point(3)
INTEGER(I4B) :: nsd, nrow

nsd = MIN(refelem%nsd, 3_I4B)
nrow = MIN(nsd, SIZE(xij, 1))

vert = 0.0_DFP
vert(1:nrow, 1:4) = xij(1:nrow, 1:4)
point = 0.0_DFP
point(1:nsd) = x(1:nsd)

IF (SameOrientation(vert(:, [1, 2, 3]), vert(:, [1, 3, 4]))) THEN
  ans = Contains_Point_Triangle(refelem, vert(:, [1, 2, 3]), point) .OR. &
        Contains_Point_Triangle(refelem, vert(:, [1, 3, 4]), point)

ELSE IF (SameOrientation(vert(:, [1, 2, 4]), vert(:, [2, 3, 4]))) THEN
  ans = Contains_Point_Triangle(refelem, vert(:, [1, 2, 4]), point) .OR. &
        Contains_Point_Triangle(refelem, vert(:, [2, 3, 4]), point)

ELSE
  ! the edges cross
  ans = .FALSE.
END IF

CONTAINS

! True if the normals of two triangles point to the same side
PURE FUNCTION SameOrientation(tri1, tri2) RESULT(isok)
  REAL(DFP), INTENT(IN) :: tri1(3, 3)
  !! vertices of the first triangle
  REAL(DFP), INTENT(IN) :: tri2(3, 3)
  !! vertices of the second triangle
  LOGICAL(LGT) :: isok
  !! also true if the area of a triangle is zero

  REAL(DFP) :: n1(3), n2(3)

  n1 = VectorProduct(tri1(:, 2) - tri1(:, 1), tri1(:, 3) - tri1(:, 1))
  n2 = VectorProduct(tri2(:, 2) - tri2(:, 1), tri2(:, 3) - tri2(:, 1))
  isok = DOT_PRODUCT(n1, n2) .GE. 0.0_DFP
END FUNCTION SameOrientation

END PROCEDURE Contains_Point_Quadrangle

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

!> author: Vikas Sharma, Ph. D.
! date:  2023-07-17
! summary: Computes the area of a parallelogram in 3D
!
!# Introduction
!
!    A parallelogram is a polygon having four sides, with the property
!    that each pair of opposite sides is paralell.
!    A parallelogram in 3D must have the property that it is "really"
!    a 2D object, that is, that the four vertices that define it lie
!    in some plane.
!    Given the first three vertices of the parallelogram (in 2D or 3D),
!    P1, P2, and P3, the fourth vertex must satisfy
!      P4 = P1 + ( P3 - P2 )
!    This routine uses the fact that the norm of the cross product
!    of two vectors is the area of the parallelogram they form:
!      Area = ( P3 - P2 ) x ( P1 - P2 ).
!
!        P4<-----P3
!        /       /
!       /       /
!      P1----->P2
!

PURE SUBROUTINE PARALLELOGRAMAREA3D(p, ans)
  REAL(DFP), INTENT(IN) :: p(3, 4)
  REAL(DFP), INTENT(OUT) :: ans
  REAL(DFP) :: cross(3)
  ! Compute the cross product vector.
  cross(1) = (p(2, 2) - p(2, 1)) * (p(3, 3) - p(3, 1)) &
          & - (p(3, 2) - p(3, 1)) * (p(2, 3) - p(2, 1))
  cross(2) = (p(3, 2) - p(3, 1)) * (p(1, 3) - p(1, 1)) &
          & - (p(1, 2) - p(1, 1)) * (p(3, 3) - p(3, 1))
  cross(3) = (p(1, 2) - p(1, 1)) * (p(2, 3) - p(2, 1)) &
          & - (p(2, 2) - p(2, 1)) * (p(1, 3) - p(1, 1))
  ans = SQRT(SUM(cross(1:3)**2))
END SUBROUTINE PARALLELOGRAMAREA3D

!----------------------------------------------------------------------------
!                                                        RefCoord_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE RefCoord_Quadrangle
CHARACTER(1) :: astr
astr = refQuadrangle(1:1)

SELECT CASE (astr)
CASE ("U", "u")
  ans(1, 1:4) = [0.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP]
  ans(2, 1:4) = [0.0_DFP, 0.0_DFP, 1.0_DFP, 1.0_DFP]

CASE DEFAULT
  ans(1, 1:4) = [-1.0_DFP, 1.0_DFP, 1.0_DFP, -1.0_DFP]
  ans(2, 1:4) = [-1.0_DFP, -1.0_DFP, 1.0_DFP, 1.0_DFP]
END SELECT
END PROCEDURE RefCoord_Quadrangle

!----------------------------------------------------------------------------
!                                             GetEdgeConnectivity_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeConnectivity_Quadrangle
INTEGER(I4B) :: opt0, order0, ii, jj, iface

opt0 = Input(default=1_I4B, option=opt)
order0 = Input(default=1_I4B, option=order)

IF (PRESENT(ncol)) ncol = 4
IF (PRESENT(nrow)) nrow = 1 + order0

SELECT CASE (opt0)
CASE (1_I4B)
  con(1:2, 1) = [1, 2]
  con(1:2, 2) = [4, 3]
  con(1:2, 3) = [1, 4]
  con(1:2, 4) = [2, 3]
CASE DEFAULT
  !! For Lagrangian polynomial
  con(1:2, 1) = [1, 2]
  con(1:2, 2) = [2, 3]
  con(1:2, 3) = [3, 4]
  con(1:2, 4) = [4, 1]
END SELECT

jj = 4
DO iface = 1, 4
  DO ii = 1, order0 - 1
    con(2 + ii, iface) = jj + ii
  END DO
  jj = jj + order0 - 1
END DO

END PROCEDURE GetEdgeConnectivity_Quadrangle

!----------------------------------------------------------------------------
!                                           GetFaceConnectivity_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Quadrangle
INTEGER(I4B) :: order0, ii, jj, iface

order0 = Input(default=math%one_i, option=order)
IF (PRESENT(ncol)) ncol = 4
IF (PRESENT(nrow)) nrow = 1 + order0

con(1:2, 1) = [1, 2]
con(1:2, 2) = [2, 3]
con(1:2, 3) = [3, 4]
con(1:2, 4) = [4, 1]

jj = 4
DO iface = 1, 4
  DO ii = 1, order0 - 1
    con(2 + ii, iface) = jj + ii
  END DO
  jj = jj + order0 - 1
END DO
END PROCEDURE GetFaceConnectivity_Quadrangle

!----------------------------------------------------------------------------
!                                               FaceShapeMetaData_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE FaceShapeMetaData_Quadrangle
INTEGER(I4B), PARAMETER :: HelpFaceData_Quadrangle(3, 4) = &
                           RESHAPE([ &
                                   2, 3, 4, &
                                   3, 4, 1, &
                                   4, 1, 2, &
                                   1, 2, 3 &
                                   ], [3, 4])
!! Column `i` holds the three vertices that follow vertex `i` in cyclic
!! order
! corner(:, i) is the position of corner i of the face in the local axes:
! x1 runs from corner 1 to corner 2, x2 from corner 1 to corner 4
INTEGER(I4B), PARAMETER :: corner(2, 4) = RESHAPE([0, 0, 1, 0, 1, 1, 0, 1], &
                                                  [2, 4])
INTEGER(I4B) :: a(4), localFaces0(4), pb, pd, db(2), dd(2)

a(1) = MINLOC(face, 1)
a(2) = HelpFaceData_Quadrangle(1, a(1))
!b
a(3) = HelpFaceData_Quadrangle(2, a(1))
!c
a(4) = HelpFaceData_Quadrangle(3, a(1))
!d

localFaces0(1:4) = face(a)
IF (PRESENT(localFaces)) THEN
  localFaces(1:4) = localFaces0(1:4)
END IF

sorted_face(1) = localFaces0(1)
sorted_face(3) = localFaces0(3)

! pb and pd are the positions in face of the two neighbours of the
! smallest vertex; pb holds the smaller one
IF (localFaces0(2) .LT. localFaces0(4)) THEN
  sorted_face(2) = localFaces0(2)
  sorted_face(4) = localFaces0(4)
  pb = a(2)
  pd = a(4)
ELSE
  sorted_face(2) = localFaces0(4)
  sorted_face(4) = localFaces0(2)
  pb = a(4)
  pd = a(2)
END IF

IF (.NOT. PRESENT(faceOrient)) RETURN

! The global axes run from the smallest vertex to pb (first) and to pd
! (second). Compare them with the local axes x1 and x2.
db = corner(:, pb) - corner(:, a(1))
dd = corner(:, pd) - corner(:, a(1))

IF (db(1) .NE. 0) THEN
  ! x1 lies along the first global axis
  faceOrient(1) = db(1)
  faceOrient(2) = dd(2)
  faceOrient(3) = 1
ELSE
  ! x1 lies along the second global axis
  faceOrient(1) = dd(1)
  faceOrient(2) = db(2)
  faceOrient(3) = -1
END IF

END PROCEDURE FaceShapeMetaData_Quadrangle

!----------------------------------------------------------------------------
!                                             GetFaceElemType_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Quadrangle1
INTEGER(I4B) :: order, elemType0

elemType0 = Input(default=TypeElemNameOpt%Quadrangle, option=elemType)
order = ElementOrder_Quadrangle(elemType0)
IF (PRESENT(faceElemType)) THEN
  faceElemType(1:4) = ElementTypeFromOrder_Line(order)
END IF
IF (PRESENT(tFaceNodes)) tFaceNodes(1:4) = order + 1
END PROCEDURE GetFaceElemType_Quadrangle1

!----------------------------------------------------------------------------
!                                             GetFaceElemType_Quadrangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Quadrangle2
INTEGER(I4B) :: order
order = ElementOrder_Quadrangle(elemType)
faceElemType = ElementTypeFromOrder_Line(order)
tFaceNodes = order + 1
END PROCEDURE GetFaceElemType_Quadrangle2

!----------------------------------------------------------------------------
!
!----------------------------------------------------------------------------

END SUBMODULE Methods
