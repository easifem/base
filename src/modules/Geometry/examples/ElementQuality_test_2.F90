!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ElementQuality of a plain ReferenceElement_
!
! Description:
!   If the element is a plain ReferenceElement_, its name selects the
!   formula. A copy of a triangle has the same quality as the triangle.
!   An element without a name has quality 0.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: ElementQuality
USE ReferenceElement_Method, ONLY: Initiate
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ReferenceTriangle_) :: tri
TYPE(ReferenceElement_) :: obj
TYPE(ReferenceElement_) :: empty
REAL(DFP) :: ans

tri = ReferenceTriangle(nsd=2)
CALL Initiate(obj, tri)

! Test 1: copy of the unit triangle
ans = ElementQuality(obj, tri%xij, QualityMeasure%area)
CALL OK(ABS(ans - 0.5_DFP) .LT. tol, "copy of a triangle: area")

ans = ElementQuality(obj, tri%xij, QualityMeasure%edgeRatio)
CALL OK(ABS(ans - 1.0_DFP / SQRT(2.0_DFP)) .LT. tol, &
        "copy of a triangle: edge ratio")

! Test 2: element without a name
ans = ElementQuality(empty, tri%xij, QualityMeasure%area)
CALL OK(ABS(ans) .LT. tol, "empty element")

END PROGRAM main
