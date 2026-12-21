!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Quality_Hexahedron gives every quality measure of a hexahedron
!
! The expected values are known in closed form.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: ElementQuality
USE ReferenceHexahedron_Method, ONLY: Initiate
USE ReferenceHexahedron_Method, ONLY: Quality_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pi = ACOS(-1.0_DFP)
REAL(DFP), PARAMETER :: r2 = SQRT(2.0_DFP)
REAL(DFP), PARAMETER :: cube(3, 8) = RESHAPE( &
                        REAL([0, 0, 0, 1, 0, 0, 1, 1, 0, 0, 1, 0, &
                              0, 0, 1, 1, 0, 1, 1, 1, 1, 0, 1, 1], DFP), &
                        [3, 8])
TYPE(ReferenceHexahedron_) :: ref
REAL(DFP) :: x(3, 8), shear(3, 8), rot(3, 3), high(3, 27)

CALL Initiate(obj=ref, nsd=3_I4B, xij=cube)

! cube
CALL Check(cube, QualityMeasure%area, 1.0_DFP, "cube: volume")
CALL Check(cube, QualityMeasure%maxAngle, pi / 2, "cube: maxAngle")
CALL Check(cube, QualityMeasure%minAngle, pi / 2, "cube: minAngle")
CALL CheckRatios(cube, "cube")

! the ratios do not change if the cube is scaled and rotated
rot = RESHAPE([2.0_DFP, 2.0_DFP, -1.0_DFP, -1.0_DFP, 2.0_DFP, 2.0_DFP, &
               2.0_DFP, -1.0_DFP, 2.0_DFP], [3, 3])
CALL CheckRatios(MATMUL(rot, cube) + 5.0_DFP, "scaled and rotated")

! a box of height 2, only the edge and aspect ratios change
x = cube
x(3, :) = 2.0_DFP * x(3, :)
CALL Check(x, QualityMeasure%area, 2.0_DFP, "box: volume")
CALL Check(x, QualityMeasure%EdgeRatio, 0.5_DFP, "box: EdgeRatio")
CALL Check(x, QualityMeasure%AngleRatio, 1.0_DFP, "box: AngleRatio")
CALL Check(x, QualityMeasure%ScaledJacobian, 1.0_DFP, "box: ScaledJacobian")
CALL Check(x, QualityMeasure%AspectRatio, 5.0_DFP / 3.0_DFP, &
           "box: AspectRatio")

! a sheared cube, two faces lean by 45 degrees
shear = cube
shear(1, :) = shear(1, :) + shear(3, :)
CALL Check(shear, QualityMeasure%area, 1.0_DFP, "shear: volume")
CALL Check(shear, QualityMeasure%maxAngle, 0.75_DFP * pi, "shear: maxAngle")
CALL Check(shear, QualityMeasure%minAngle, pi / 4, "shear: minAngle")
CALL Check(shear, QualityMeasure%AngleRatio, 0.5_DFP, "shear: AngleRatio")
CALL Check(shear, QualityMeasure%EdgeRatio, 1.0_DFP / r2, &
           "shear: EdgeRatio")
CALL Check(shear, QualityMeasure%AspectRatio, &
           2.0_DFP * (1.0_DFP + r2) / 3.0_DFP, "shear: AspectRatio")
CALL Check(shear, QualityMeasure%ScaledJacobian, 1.0_DFP / r2, &
           "shear: ScaledJacobian")

! only the scaled Jacobian and the volume see an inverted cube
x = cube
x(3, :) = -x(3, :)
CALL Check(x, QualityMeasure%ScaledJacobian, -1.0_DFP, &
           "inverted: ScaledJacobian")
CALL Check(x, QualityMeasure%area, -1.0_DFP, "inverted: volume")
CALL Check(x, QualityMeasure%AspectRatio, 1.0_DFP, "inverted: AspectRatio")

! one inverted corner gives a negative scaled Jacobian
x = cube
x(:, 7) = 0.3_DFP
CALL OK(Quality_Hexahedron(ref, x, QualityMeasure%ScaledJacobian) &
        .LT. 0.0_DFP, "one inverted corner: ScaledJacobian < 0")

! a flat hexahedron, and a hexahedron that is a point
x = cube
x(3, :) = 0.0_DFP
CALL Check(x, QualityMeasure%ScaledJacobian, 0.0_DFP, "flat: ScaledJacobian")
CALL OK(Quality_Hexahedron(ref, x, QualityMeasure%AspectRatio) &
        .GE. HUGE(1.0_DFP), "flat: AspectRatio is HUGE")
x = 0.0_DFP
CALL Check(x, QualityMeasure%EdgeRatio, 0.0_DFP, "point: EdgeRatio")
CALL Check(x, QualityMeasure%minAngle, 0.0_DFP, "point: minAngle")

! not defined for a hexahedron, and an unknown measure
CALL Check(cube, QualityMeasure%RadiusRatio, 0.0_DFP, "RadiusRatio is 0")
CALL Check(cube, -1_I4B, 0.0_DFP, "unknown measure gives 0")

! the nodes after the first eight are not used
high = 1.0E3_DFP
high(:, 1:8) = cube
CALL CheckRatios(high, "27 nodes")

! ElementQuality calls the same function
CALL OK(ABS(ElementQuality(ref, shear, QualityMeasure%minAngle) &
            - pi / 4) .LT. tol, "ElementQuality agrees")

CONTAINS

! Compares a quality measure with the expected value
SUBROUTINE Check(xij, measure, expected, msg)
  REAL(DFP), INTENT(IN) :: xij(:, :), expected
  INTEGER(I4B), INTENT(IN) :: measure
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(ABS(Quality_Hexahedron(ref, xij, measure) - expected) .LT. tol, msg)
END SUBROUTINE Check

! The normalized measures are 1 for a cube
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
