!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Quality_Pyramid gives every quality measure of a pyramid
!
! The expected values are known in closed form. The regular pyramid has a
! square base, and all its edges have length 1.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferencePyramid_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: ElementQuality
USE ReferencePyramid_Method, ONLY: Initiate
USE ReferencePyramid_Method, ONLY: Quality_Pyramid
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pi = ACOS(-1.0_DFP)
REAL(DFP), PARAMETER :: r2 = SQRT(2.0_DFP), r3 = SQRT(3.0_DFP)
!! square base of side 2, height 1
REAL(DFP), PARAMETER :: biunit(3, 5) = RESHAPE( &
                        REAL([-1, -1, 0, 1, -1, 0, 1, 1, 0, -1, 1, 0, &
                              0, 0, 1], DFP), [3, 5])
TYPE(ReferencePyramid_) :: ref
REAL(DFP) :: regular(3, 5), x(3, 5), rot(3, 3), high(3, 14)

CALL Initiate(obj=ref, nsd=3_I4B, xij=biunit)

regular = 0.5_DFP * biunit
regular(3, 5) = 1.0_DFP / r2

! regular pyramid
CALL Check(regular, QualityMeasure%area, r2 / 6.0_DFP, "regular: volume")
CALL Check(regular, QualityMeasure%maxAngle, ACOS(-1.0_DFP / 3.0_DFP), &
           "regular: maxAngle")
CALL Check(regular, QualityMeasure%minAngle, ACOS(1.0_DFP / r3), &
           "regular: minAngle")
CALL CheckRatios(regular, "regular")

! the ratios do not change if the pyramid is scaled and rotated
rot = RESHAPE([2.0_DFP, 2.0_DFP, -1.0_DFP, -1.0_DFP, 2.0_DFP, 2.0_DFP, &
               2.0_DFP, -1.0_DFP, 2.0_DFP], [3, 3])
CALL CheckRatios(MATMUL(rot, regular) + 5.0_DFP, "scaled and rotated")

! biunit pyramid
CALL Check(biunit, QualityMeasure%area, 4.0_DFP / 3.0_DFP, "biunit: volume")
CALL Check(biunit, QualityMeasure%maxAngle, 2.0_DFP * pi / 3.0_DFP, &
           "biunit: maxAngle")
CALL Check(biunit, QualityMeasure%minAngle, pi / 4, "biunit: minAngle")
CALL Check(biunit, QualityMeasure%AngleRatio, &
           0.25_DFP * pi / ACOS(1.0_DFP / r3), "biunit: AngleRatio")
CALL Check(biunit, QualityMeasure%EdgeRatio, 0.5_DFP * r3, &
           "biunit: EdgeRatio")
CALL Check(biunit, QualityMeasure%AspectRatio, &
           (r2 + 2.0_DFP) / (1.0_DFP + r3), "biunit: AspectRatio")
CALL Check(biunit, QualityMeasure%ScaledJacobian, r2 / r3, &
           "biunit: ScaledJacobian")

! the scaled Jacobian of a tall pyramid is not more than 1
x = regular
x(3, 5) = 2.0_DFP
CALL Check(x, QualityMeasure%ScaledJacobian, 1.0_DFP, &
           "tall: ScaledJacobian")
CALL Check(x, QualityMeasure%EdgeRatio, r2 / 3.0_DFP, "tall: EdgeRatio")

! only the scaled Jacobian and the volume see an inverted pyramid
x = regular
x(3, :) = -x(3, :)
CALL Check(x, QualityMeasure%ScaledJacobian, -1.0_DFP, &
           "inverted: ScaledJacobian")
CALL Check(x, QualityMeasure%area, -r2 / 6.0_DFP, "inverted: volume")
CALL Check(x, QualityMeasure%AspectRatio, 1.0_DFP, "inverted: AspectRatio")

! a base that is not convex gives a negative scaled Jacobian
x = regular
x(1:2, 3) = -0.25_DFP
CALL OK(Quality_Pyramid(ref, x, QualityMeasure%ScaledJacobian) &
        .LT. 0.0_DFP, "one inverted corner: ScaledJacobian < 0")

! a flat pyramid, and a pyramid that is a point
x = regular
x(3, :) = 0.0_DFP
CALL Check(x, QualityMeasure%ScaledJacobian, 0.0_DFP, "flat: ScaledJacobian")
CALL OK(Quality_Pyramid(ref, x, QualityMeasure%AspectRatio) &
        .GE. HUGE(1.0_DFP), "flat: AspectRatio is HUGE")
x = 0.0_DFP
CALL Check(x, QualityMeasure%EdgeRatio, 0.0_DFP, "point: EdgeRatio")
CALL Check(x, QualityMeasure%minAngle, 0.0_DFP, "point: minAngle")

! not defined for a pyramid, and an unknown measure
CALL Check(regular, QualityMeasure%RadiusRatio, 0.0_DFP, "RadiusRatio is 0")
CALL Check(regular, -1_I4B, 0.0_DFP, "unknown measure gives 0")

! the nodes after the first five are not used
high = 1.0E3_DFP
high(:, 1:5) = regular
CALL CheckRatios(high, "14 nodes")

! ElementQuality calls the same function
CALL OK(ABS(ElementQuality(ref, biunit, QualityMeasure%minAngle) &
            - pi / 4) .LT. tol, "ElementQuality agrees")

CONTAINS

! Compares a quality measure with the expected value
SUBROUTINE Check(xij, measure, expected, msg)
  REAL(DFP), INTENT(IN) :: xij(:, :), expected
  INTEGER(I4B), INTENT(IN) :: measure
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(ABS(Quality_Pyramid(ref, xij, measure) - expected) .LT. tol, msg)
END SUBROUTINE Check

! The normalized measures are 1 for a regular pyramid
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
