!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Quality_Prism gives every quality measure of a prism
!
! The expected values are known in closed form. The regular prism has
! equilateral triangles and square faces, all with edges of length 1.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferencePrism_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: ElementQuality
USE ReferencePrism_Method, ONLY: Initiate
USE ReferencePrism_Method, ONLY: Quality_Prism
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pi = ACOS(-1.0_DFP)
REAL(DFP), PARAMETER :: r2 = SQRT(2.0_DFP), r3 = SQRT(3.0_DFP)
!! unit right prism, vertex 1 is at the right angle
REAL(DFP), PARAMETER :: unit(3, 6) = RESHAPE( &
                        REAL([0, 0, 0, 1, 0, 0, 0, 1, 0, &
                              0, 0, 1, 1, 0, 1, 0, 1, 1], DFP), [3, 6])
TYPE(ReferencePrism_) :: ref
REAL(DFP) :: regular(3, 6), x(3, 6), rot(3, 3), high(3, 15)

CALL Initiate(obj=ref, nsd=3_I4B, xij=unit)

regular = unit
regular(1, [3, 6]) = 0.5_DFP
regular(2, [3, 6]) = 0.5_DFP * r3

! Test 1: regular prism
CALL Check(regular, QualityMeasure%area, r3 / 4.0_DFP, "regular: volume")
CALL Check(regular, QualityMeasure%maxAngle, pi / 2, "regular: maxAngle")
CALL Check(regular, QualityMeasure%minAngle, pi / 3, "regular: minAngle")
CALL CheckRatios(regular, "regular")

! Test 2: the ratios do not change if the prism is scaled and rotated
rot = RESHAPE([2.0_DFP, 2.0_DFP, -1.0_DFP, -1.0_DFP, 2.0_DFP, 2.0_DFP, &
               2.0_DFP, -1.0_DFP, 2.0_DFP], [3, 3])
CALL CheckRatios(MATMUL(rot, regular) + 5.0_DFP, "scaled and rotated")

! Test 3: unit right prism
CALL Check(unit, QualityMeasure%area, 0.5_DFP, "unit: volume")
CALL Check(unit, QualityMeasure%maxAngle, pi / 2, "unit: maxAngle")
CALL Check(unit, QualityMeasure%minAngle, pi / 4, "unit: minAngle")
CALL Check(unit, QualityMeasure%AngleRatio, 0.75_DFP, "unit: AngleRatio")
CALL Check(unit, QualityMeasure%EdgeRatio, 1.0_DFP / r2, "unit: EdgeRatio")
CALL Check(unit, QualityMeasure%AspectRatio, &
           r2 * (3.0_DFP + r2) / (1.0_DFP + 2.0_DFP * r3), &
           "unit: AspectRatio")
CALL Check(unit, QualityMeasure%ScaledJacobian, r2 / r3, &
           "unit: ScaledJacobian")

! Test 4: a prism of height 2, only the edge and aspect ratios change
x = regular
x(3, :) = 2.0_DFP * x(3, :)
CALL Check(x, QualityMeasure%EdgeRatio, 0.5_DFP, "tall: EdgeRatio")
CALL Check(x, QualityMeasure%AngleRatio, 1.0_DFP, "tall: AngleRatio")
CALL Check(x, QualityMeasure%ScaledJacobian, 1.0_DFP, "tall: ScaledJacobian")
CALL Check(x, QualityMeasure%AspectRatio, &
           (1.0_DFP + 4.0_DFP * r3) / (1.0_DFP + 2.0_DFP * r3), &
           "tall: AspectRatio")

! Test 5: only the scaled Jacobian and the volume see an inverted prism
x = regular
x(3, :) = -x(3, :)
CALL Check(x, QualityMeasure%ScaledJacobian, -1.0_DFP, &
           "inverted: ScaledJacobian")
CALL Check(x, QualityMeasure%area, -r3 / 4.0_DFP, "inverted: volume")
CALL Check(x, QualityMeasure%AspectRatio, 1.0_DFP, "inverted: AspectRatio")

! Test 6: one inverted corner gives a negative scaled Jacobian
x = regular
x(3, 4) = -0.5_DFP
CALL OK(Quality_Prism(ref, x, QualityMeasure%ScaledJacobian) .LT. 0.0_DFP, &
        "one inverted corner: ScaledJacobian < 0")

! Test 7: a flat prism, and a prism that is a point
x = regular
x(3, :) = 0.0_DFP
CALL Check(x, QualityMeasure%EdgeRatio, 0.0_DFP, "flat: EdgeRatio")
CALL Check(x, QualityMeasure%ScaledJacobian, 0.0_DFP, "flat: ScaledJacobian")
CALL OK(Quality_Prism(ref, x, QualityMeasure%AspectRatio) &
        .GE. HUGE(1.0_DFP), "flat: AspectRatio is HUGE")
x = 0.0_DFP
CALL Check(x, QualityMeasure%EdgeRatio, 0.0_DFP, "point: EdgeRatio")
CALL Check(x, QualityMeasure%minAngle, 0.0_DFP, "point: minAngle")

! Test 8: not defined for a prism, and an unknown measure
CALL Check(regular, QualityMeasure%RadiusRatio, 0.0_DFP, "RadiusRatio is 0")
CALL Check(regular, -1_I4B, 0.0_DFP, "unknown measure gives 0")

! Test 9: the nodes after the first six are not used
high = 1.0E3_DFP
high(:, 1:6) = regular
CALL CheckRatios(high, "15 nodes")

! Test 10: ElementQuality calls the same function
CALL OK(ABS(ElementQuality(ref, unit, QualityMeasure%minAngle) - pi / 4) &
        .LT. tol, "ElementQuality agrees")

CONTAINS

! Compares a quality measure with the expected value
SUBROUTINE Check(xij, measure, expected, msg)
  REAL(DFP), INTENT(IN) :: xij(:, :), expected
  INTEGER(I4B), INTENT(IN) :: measure
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(ABS(Quality_Prism(ref, xij, measure) - expected) .LT. tol, msg)
END SUBROUTINE Check

! The normalized measures are 1 for a regular prism
SUBROUTINE CheckRatios(xij, msg)
  REAL(DFP), INTENT(IN) :: xij(:, :)
  CHARACTER(*), INTENT(IN) :: msg

  CALL Check(xij, QualityMeasure%AngleRatio, 1.0_DFP, msg//": AngleRatio")
  CALL Check(xij, QualityMeasure%EdgeRatio, 1.0_DFP, msg//": EdgeRatio")
  CALL Check(xij, QualityMeasure%AspectRatio, 1.0_DFP, msg//": AspectRatio")
  CALL Check(xij, QualityMeasure%ScaledJacobian, 1.0_DFP, &
             msg//": ScaledJacobian")
END SUBROUTINE CheckRatios

END PROGRAM main
