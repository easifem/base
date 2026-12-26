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
! summary:         This submodule contains methods for [[ReferenceLine_]]

SUBMODULE(ReferenceLine_Method) Methods
USE ApproxUtility, ONLY: OPERATOR(.approxeq.)
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: TypeLineNameOpt
USE BaseType, ONLY: TypePointNameOpt
USE Display_Method, ONLY: ToString
USE LineInterpolationUtility, ONLY: InterpolationPoint_Line
USE ReallocateUtility, ONLY: Reallocate
USE ReferenceElement_Method, ONLY: DEALLOCATE
USE ReferenceElement_Method, ONLY: ElementType
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE String_Class, ONLY: String
USE StringUtility, ONLY: UpperCase
IMPLICIT NONE

CONTAINS

!----------------------------------------------------------------------------
!                                                          ElementName_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementName_Line
SELECT CASE (elemType)
CASE (TypePointNameOpt%Point1)
  ans = "Point1"
CASE (TypeLineNameOpt%Line2)
  ans = "Line2"
CASE (TypeLineNameOpt%Line3)
  ans = "Line3"
CASE (TypeLineNameOpt%Line4)
  ans = "Line4"
CASE (TypeLineNameOpt%Line5)
  ans = "Line5"
CASE (TypeLineNameOpt%Line6)
  ans = "Line6"
CASE (TypeLineNameOpt%Line7)
  ans = "Line7"
CASE (TypeLineNameOpt%Line8)
  ans = "Line8"
CASE (TypeLineNameOpt%Line9)
  ans = "Line9"
CASE (TypeLineNameOpt%Line10)
  ans = "Line10"
CASE (TypeLineNameOpt%Line11)
  ans = "Line11"
CASE DEFAULT
  ans = "NONE"
END SELECT
END PROCEDURE ElementName_Line

!----------------------------------------------------------------------------
!                                                     FacetTopology_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetTopology_Line
ans(1)%nptrs = nptrs([1])
ans(1)%xiDimension = 0
ans(1)%name = TypePointNameOpt%Point1

ans(2)%nptrs = nptrs([2])
ans(2)%xiDimension = 0
ans(2)%name = TypePointNameOpt%Point1
END PROCEDURE FacetTopology_Line

!----------------------------------------------------------------------------
!                                                         TotalEntities_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalEntities_Line
ans(1) = TotalNodesInElement_Line(elemType)
ans(2) = 1
ans(3:4) = 0
END PROCEDURE TotalEntities_Line

!----------------------------------------------------------------------------
!                                                   TotalNodesInElement_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE TotalNodesInElement_Line
SELECT CASE (elemType)
CASE (TypePointNameOpt%Point1)
  ans = 1
CASE (TypeLineNameOpt%Line2)
  ans = 2
CASE (TypeLineNameOpt%Line3)
  ans = 3
CASE (TypeLineNameOpt%Line4)
  ans = 4
CASE (TypeLineNameOpt%Line5)
  ans = 5
CASE (TypeLineNameOpt%Line6)
  ans = 6
CASE (TypeLineNameOpt%Line7)
  ans = 7
CASE (TypeLineNameOpt%Line8)
  ans = 8
CASE (TypeLineNameOpt%Line9)
  ans = 9
CASE (TypeLineNameOpt%Line10)
  ans = 10
CASE (TypeLineNameOpt%Line11)
  ans = 11
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE TotalNodesInElement_Line

!----------------------------------------------------------------------------
!                                                         ElementOrder_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementOrder_Line
SELECT CASE (elemType)
CASE (TypeLineNameOpt%Line2)
  ans = 1
CASE (TypeLineNameOpt%Line3)
  ans = 2
CASE (TypeLineNameOpt%Line4)
  ans = 3
CASE (TypeLineNameOpt%Line5)
  ans = 4
CASE (TypeLineNameOpt%Line6)
  ans = 5
CASE (TypeLineNameOpt%Line7)
  ans = 6
CASE (TypeLineNameOpt%Line8)
  ans = 7
CASE (TypeLineNameOpt%Line9)
  ans = 8
CASE (TypeLineNameOpt%Line10)
  ans = 9
CASE (TypeLineNameOpt%Line11)
  ans = 10
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementOrder_Line

!----------------------------------------------------------------------------
!                                                          ElementType_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementType_Line
SELECT CASE (elemName)
CASE ("Line1", "Point", "Point1")
  ans = TypePointNameOpt%Point1
CASE ("Line2", "Line")
  ans = TypeLineNameOpt%Line2
CASE ("Line3")
  ans = TypeLineNameOpt%Line3
CASE ("Line4")
  ans = TypeLineNameOpt%Line4
CASE ("Line5")
  ans = TypeLineNameOpt%Line5
CASE ("Line6")
  ans = TypeLineNameOpt%Line6
CASE ("Line7")
  ans = TypeLineNameOpt%Line7
CASE ("Line8")
  ans = TypeLineNameOpt%Line8
CASE ("Line9")
  ans = TypeLineNameOpt%Line9
CASE ("Line10")
  ans = TypeLineNameOpt%Line10
CASE ("Line11")
  ans = TypeLineNameOpt%Line11
CASE DEFAULT
  ans = 0
END SELECT
END PROCEDURE ElementType_Line

!----------------------------------------------------------------------------
!                                                        FacetElements_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Line1
INTEGER(I4B) :: ii
INTEGER(I4B) :: nptrs(1)
REAL(DFP), PARAMETER :: DefaultRefCoord_Line(3, 2) = &
                        RESHAPE([-1, 0, 0, 1, 0, 0], [3, 2])

DO ii = 1, 2
  nptrs = refelem%topology(ii)%nptrs
  ! clear the old content, so the routine can be called again
  CALL DEALLOCATE (ans(ii))
  CALL Reallocate(ans(ii)%xij, 3_I4B, 1)
  ans(ii)%xij(1:3, 1) = DefaultRefCoord_Line(1:3, ii)
  ans(ii)%entityCounts = [1, 0, 0, 0]
  ans(ii)%xiDimension = 0
  ans(ii)%name = TypePointNameOpt%Point1
  ans(ii)%interpolationPointType = refelem%interpolationPointType
  ans(ii)%order = 0
  ans(ii)%nsd = refelem%nsd
  ALLOCATE (ans(ii)%topology(1))
  ans(ii)%topology(1) = Referencetopology( &
                        nptrs=nptrs, name=TypePointNameOpt%Point1)
  ans(ii)%highOrderElement => NULL()
END DO
END PROCEDURE FacetElements_Line1

!----------------------------------------------------------------------------
!                                                        FacetElements_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE FacetElements_Line2
INTEGER(I4B), PARAMETER :: nptrs(2) = [1, 2]
INTEGER(I4B) :: ii
REAL(DFP), PARAMETER :: DefaultRefCoord_Line(3, 2) = &
                        RESHAPE([-1, 0, 0, 1, 0, 0], [3, 2])

DO ii = 1, 2
  ! clear the old content, so the routine can be called again
  CALL DEALLOCATE (ans(ii))
  ans(ii)%xij = RESHAPE(DefaultRefCoord_Line(1:3, ii), [3, 1])
  ans(ii)%entityCounts = [1, 0, 0, 0]
  ans(ii)%xiDimension = 0
  ans(ii)%name = TypePointNameOpt%Point1
  ans(ii)%interpolationPointType = TypeInterpolationOpt%Equidistance
  ans(ii)%order = 0
  ans(ii)%nsd = nsd
  ALLOCATE (ans(ii)%topology(1))
  ans(ii)%topology(1) = Referencetopology( &
                        nptrs=nptrs(ii:ii), name=TypePointNameOpt%Point1)
  ans(ii)%highOrderElement => NULL()
END DO
END PROCEDURE FacetElements_Line2

!----------------------------------------------------------------------------
!                                                  ElementTypeFromOrder_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE ElementTypeFromOrder_Line
SELECT CASE (order)
CASE (1)
  ans = TypeLineNameOpt%Line2
CASE (2)
  ans = TypeLineNameOpt%Line3
CASE (3)
  ans = TypeLineNameOpt%Line4
CASE (4)
  ans = TypeLineNameOpt%Line5
CASE (5)
  ans = TypeLineNameOpt%Line6
CASE (6)
  ans = TypeLineNameOpt%Line7
CASE (7)
  ans = TypeLineNameOpt%Line8
CASE (8)
  ans = TypeLineNameOpt%Line9
CASE (9)
  ans = TypeLineNameOpt%Line10
CASE (10)
  ans = TypeLineNameOpt%Line11
CASE default
  ans = 0
END SELECT
END PROCEDURE ElementTypeFromOrder_Line

!----------------------------------------------------------------------------
!                                                                   Initiate
!----------------------------------------------------------------------------

MODULE PROCEDURE Initiate_Ref_Line
REAL(DFP) :: unit_xij(1, 2), biunit_xij(1, 2)

CALL DEALLOCATE (obj)

unit_xij = RefCoord_Line("UNIT")
biunit_xij = RefCoord_Line("BIUNIT")

IF (PRESENT(xij)) THEN
  obj%xij = xij(1:1, 1:2)
  IF (ALL(obj%xij(1:1, 1:2) .approxeq. unit_xij)) THEN
    obj%domainName = "UNIT"
  ELSE IF (ALL(obj%xij(1:1, 1:2) .approxeq. biunit_xij)) THEN
    obj%domainName = "BIUNIT"
  ELSE
    obj%domainName = "GENERAL"
  END IF
ELSE
  IF (PRESENT(domainName)) THEN
    obj%domainName = UpperCase(domainName)
    ! without xij only UNIT and BIUNIT have coordinates;
    ! any other name falls back to BIUNIT
    IF (obj%domainName .NE. "UNIT") obj%domainName = "BIUNIT"
    obj%xij = RefCoord_Line(obj%domainName)
  ELSE
    obj%domainName = "BIUNIT"
    obj%xij = RefCoord_Line(obj%domainName)
  END IF
END IF

obj%entityCounts = [2, 1, 0, 0]
obj%xiDimension = 1
obj%order = 1
obj%nsd = nsd
obj%name = TypeLineNameOpt%Line2
ALLOCATE (obj%topology(3))
obj%topology(1) = ReferenceTopology([1], TypePointNameOpt%Point1)
obj%topology(2) = ReferenceTopology([2], TypePointNameOpt%Point1)
obj%topology(3) = ReferenceTopology([1, 2], TypeLineNameOpt%Line2)
obj%highorderElement => HighOrderElement_Line
END PROCEDURE Initiate_Ref_Line

!----------------------------------------------------------------------------
!                                                              ReferenceLine
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Line
CALL Initiate_Ref_Line(obj=obj, nsd=nsd, xij=xij, domainName=domainName)
END PROCEDURE Reference_Line

!----------------------------------------------------------------------------
!                                                     ReferenceLine_Pointer
!----------------------------------------------------------------------------

MODULE PROCEDURE Reference_Line_Pointer_1
ALLOCATE (obj)
CALL Initiate_Ref_Line(obj=obj, nsd=nsd, xij=xij, domainName=domainName)
END PROCEDURE Reference_Line_Pointer_1

!----------------------------------------------------------------------------
!                                                           LagrangeElement
!----------------------------------------------------------------------------

MODULE PROCEDURE HighOrderElement_Line
INTEGER(I4B) :: nns, i

! clear the old content, so the routine can be called again
CALL DEALLOCATE (obj)

obj%xij = InterpolationPoint_Line( &
          xij=refelem%xij, &
          order=order, &
          ipType=ipType, &
          layout="VEFC")

obj%domainName = refelem%domainName
obj%nsd = refelem%nsd
nns = SIZE(obj%xij, 2)
obj%entityCounts = [nns, 1, 0, 0]
obj%xiDimension = 1
obj%order = order
obj%interpolationPointType = ipType
obj%name = ElementType("Line"//ToString(nns))
ALLOCATE (obj%topology(nns + 1))
DO CONCURRENT(i=1:nns)
  obj%topology(i) = ReferenceTopology([i], TypePointNameOpt%Point1)
END DO
obj%topology(nns + 1) = ReferenceTopology([(i, i=1, nns)], obj%name)
END PROCEDURE HighOrderElement_Line

!----------------------------------------------------------------------------
!                                                              MeasureSimplex
!----------------------------------------------------------------------------

MODULE PROCEDURE Measure_Simplex_Line
SELECT CASE (SIZE(xij, 1))
CASE (1)
  Ans = ABS(xij(1, 1) - xij(1, 2))
CASE (2)
  Ans = SQRT((xij(1, 1) - xij(1, 2))**2 &
    & + (xij(2, 1) - xij(2, 2))**2)
CASE default
  Ans = SQRT((xij(1, 1) - xij(1, 2))**2 &
    & + (xij(2, 1) - xij(2, 2))**2 &
    & + (xij(3, 1) - xij(3, 2))**2)
END SELECT
END PROCEDURE Measure_Simplex_Line

!----------------------------------------------------------------------------
!                                                               Quality_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE Quality_Line
! every segment of positive length is a perfect line element
IF (Measure_Simplex_Line(refelem, xij) .GT. 0.0_DFP) THEN
  ans = 1.0_DFP
ELSE
  ans = 0.0_DFP
END IF
END PROCEDURE Quality_Line

!----------------------------------------------------------------------------
!                                                        Contains_Point_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE Contains_Point_Line
REAL(DFP), PARAMETER :: tol = SQRT(EPSILON(1.0_DFP))
REAL(DFP) :: d(3), r(3), dd, t
INTEGER(I4B) :: nsd, nrow

nsd = MIN(refelem%nsd, 3_I4B)
nrow = MIN(nsd, SIZE(xij, 1))

d = 0.0_DFP
d(1:nrow) = xij(1:nrow, 2) - xij(1:nrow, 1)

r = 0.0_DFP
r(1:nsd) = x(1:nsd)
r(1:nrow) = r(1:nrow) - xij(1:nrow, 1)

dd = DOT_PRODUCT(d, d)
ans = .FALSE.
IF (dd .GT. 0.0_DFP) THEN
  t = DOT_PRODUCT(r, d) / dd
  ans = t .GE. -tol .AND. t .LE. 1.0_DFP + tol .AND. &
        NORM2(r - t * d) .LE. tol * SQRT(dd)
END IF
END PROCEDURE Contains_Point_Line

!----------------------------------------------------------------------------
!                                                              RefCoord_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE RefCoord_Line
CHARACTER(1) :: astr

! first letter, a blank for an empty name
astr = refLine
SELECT CASE (astr)
CASE ("U", "u")
  ans(1, 1:2) = [0.0_DFP, 1.0_DFP]
CASE DEFAULT
  ! BIUNIT, also the fallback for an unknown name
  ans(1, 1:2) = [-1.0_DFP, 1.0_DFP]
END SELECT
END PROCEDURE RefCoord_Line

!----------------------------------------------------------------------------
!                                                 GetEdgeElemType_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE GetEdgeConnectivity_Line
IF (PRESENT(nrow)) nrow = 1
IF (PRESENT(ncol)) ncol = 2
con(1, 1) = 1
con(1, 2) = 2
END PROCEDURE GetEdgeConnectivity_Line

!----------------------------------------------------------------------------
!                                                 GetFaceElemType_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Line1
IF (PRESENT(faceElemType)) faceElemType(1:2) = TypePointNameOpt%Point1
IF (PRESENT(tFaceNodes)) tFaceNodes(1:2) = 1_I4B
END PROCEDURE GetFaceElemType_Line1

!----------------------------------------------------------------------------
!                                                 GetFaceElemType_Line
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceElemType_Line2
faceElemType = TypePointNameOpt%Point1
tFaceNodes = 1_I4B
END PROCEDURE GetFaceElemType_Line2

!----------------------------------------------------------------------------
!                                               GetFaceConnectivity_Triangle
!----------------------------------------------------------------------------

MODULE PROCEDURE GetFaceConnectivity_Line
IF (PRESENT(nrow)) nrow = 1
IF (PRESENT(ncol)) ncol = 2
con(1, 1) = 1
con(1, 2) = 2
END PROCEDURE GetFaceConnectivity_Line

END SUBMODULE Methods
