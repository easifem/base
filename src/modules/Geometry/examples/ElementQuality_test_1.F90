!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Quality of an element with ElementQuality
!
! Description:
!   ElementQuality returns a quality measure of an element with vertex
!   coordinates xij. The measure is a member of QualityMeasure, for
!   example area, edgeRatio or radiusRatio. An equilateral triangle has
!   edge ratio 1 and radius ratio 1.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: ElementQuality
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ReferenceTriangle_) :: obj
REAL(DFP) :: xij(2, 3)

obj = ReferenceTriangle(nsd=2)

! Test 1: area of the unit triangle
CALL OK(ABS(ElementQuality(obj, obj%xij, QualityMeasure%area) - 0.5_DFP) &
        .LT. tol, "area")

! Test 2: an equilateral triangle
xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, &
               0.5_DFP, SQRT(3.0_DFP) / 2.0_DFP], [2, 3])
CALL OK(ABS(ElementQuality(obj, xij, QualityMeasure%edgeRatio) &
            - 1.0_DFP) .LT. tol, "equilateral: edge ratio is 1")
CALL OK(ABS(ElementQuality(obj, xij, QualityMeasure%radiusRatio) &
            - 1.0_DFP) .LT. tol, "equilateral: radius ratio is 1")

! Test 3: the unit triangle has edge ratio 1 / sqrt(2)
CALL OK(ABS(ElementQuality(obj, obj%xij, QualityMeasure%edgeRatio) &
            - 1.0_DFP / SQRT(2.0_DFP)) .LT. tol, "unit triangle: edge ratio")

END PROGRAM main
