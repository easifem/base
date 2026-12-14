!> author: Vikas Sharma, Ph.D.
! date: 2026-12-14
! summary: Quality measures of a quadrangle (issue #233).
!
! Checks every member of `QualityMeasure` on a unit square, a 2x1
! rectangle, a parallelogram with a 45 degree angle, a square in 3D,
! a clockwise square and a non-convex quadrangle.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceQuadrangle_Method, ONLY: Quality_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pi = 3.14159265358979323846264338327950288_DFP
TYPE(ReferenceQuadrangle_) :: ref2, ref3
REAL(DFP) :: xij(2, 4), x3(3, 4), r2

ref2 = ReferenceQuadrangle(nsd=2_I4B, domainName="UNIT")
ref3 = ReferenceQuadrangle(nsd=3_I4B, domainName="UNIT")
r2 = SQRT(2.0_DFP)

! unit square
xij = RESHAPE([0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, &
               1.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 4])
CALL check(ref2, xij, QualityMeasure%area, 1.0_DFP, "square: area")
CALL check(ref2, xij, QualityMeasure%maxAngle, pi / 2, &
           "square: maxAngle")
CALL check(ref2, xij, QualityMeasure%minAngle, pi / 2, &
           "square: minAngle")
CALL check(ref2, xij, QualityMeasure%AngleRatio, 1.0_DFP, &
           "square: AngleRatio")
CALL check(ref2, xij, QualityMeasure%EdgeRatio, 1.0_DFP, &
           "square: EdgeRatio")
CALL check(ref2, xij, QualityMeasure%AspectRatio, 1.0_DFP, &
           "square: AspectRatio")
CALL check(ref2, xij, QualityMeasure%ScaledJacobian, 1.0_DFP, &
           "square: ScaledJacobian")
CALL check(ref2, xij, QualityMeasure%Default, 1.0_DFP, &
           "square: Default is AspectRatio")
CALL check(ref2, xij, QualityMeasure%RadiusRatio, 0.0_DFP, &
           "square: RadiusRatio is not supported, gives 0")

! 2x1 rectangle
xij = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
               2.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 4])
CALL check(ref2, xij, QualityMeasure%area, 2.0_DFP, "rectangle: area")
CALL check(ref2, xij, QualityMeasure%EdgeRatio, 0.5_DFP, &
           "rectangle: EdgeRatio")
CALL check(ref2, xij, QualityMeasure%AspectRatio, 1.5_DFP, &
           "rectangle: AspectRatio")
CALL check(ref2, xij, QualityMeasure%ScaledJacobian, 1.0_DFP, &
           "rectangle: ScaledJacobian")

! parallelogram with angles of 45 and 135 degrees
xij = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
               3.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP], [2, 4])
CALL check(ref2, xij, QualityMeasure%area, 2.0_DFP, &
           "parallelogram: area")
CALL check(ref2, xij, QualityMeasure%minAngle, pi / 4, &
           "parallelogram: minAngle")
CALL check(ref2, xij, QualityMeasure%maxAngle, 3 * pi / 4, &
           "parallelogram: maxAngle")
CALL check(ref2, xij, QualityMeasure%AngleRatio, 0.5_DFP, &
           "parallelogram: AngleRatio")
CALL check(ref2, xij, QualityMeasure%EdgeRatio, r2 / 2, &
           "parallelogram: EdgeRatio")
CALL check(ref2, xij, QualityMeasure%AspectRatio, 1.0_DFP + r2 / 2, &
           "parallelogram: AspectRatio")
CALL check(ref2, xij, QualityMeasure%ScaledJacobian, r2 / 2, &
           "parallelogram: ScaledJacobian")

! unit square in the x-z plane
x3 = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
              1.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], &
             [3, 4])
CALL check(ref3, x3, QualityMeasure%area, 1.0_DFP, "3D square: area")
CALL check(ref3, x3, QualityMeasure%minAngle, pi / 2, &
           "3D square: minAngle")
CALL check(ref3, x3, QualityMeasure%AspectRatio, 1.0_DFP, &
           "3D square: AspectRatio")
CALL check(ref3, x3, QualityMeasure%ScaledJacobian, 1.0_DFP, &
           "3D square: ScaledJacobian")

! clockwise unit square: inverted in 2D
xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, &
               1.0_DFP, 1.0_DFP, 1.0_DFP, 0.0_DFP], [2, 4])
CALL check(ref2, xij, QualityMeasure%ScaledJacobian, -1.0_DFP, &
           "clockwise square: ScaledJacobian")

! non-convex quadrangle: vertex 3 is a reflex corner
xij = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
               0.5_DFP, 0.5_DFP, 0.0_DFP, 2.0_DFP], [2, 4])
CALL OK(Quality_Quadrangle(ref2, xij, QualityMeasure%ScaledJacobian) &
        < 0.0_DFP, "non-convex: ScaledJacobian is negative")
CALL check(ref2, xij, QualityMeasure%maxAngle, &
           2 * pi - ACOS(-0.6_DFP), "non-convex: maxAngle is reflex")

CONTAINS

SUBROUTINE check(ref, x, measure, expected, msg)
  TYPE(ReferenceQuadrangle_), INTENT(IN) :: ref
  REAL(DFP), INTENT(IN) :: x(:, :)
  INTEGER(I4B), INTENT(IN) :: measure
  REAL(DFP), INTENT(IN) :: expected
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP) :: got

  got = Quality_Quadrangle(ref, x, measure)
  CALL OK(ABS(got - expected) < tol, msg)
END SUBROUTINE check

END PROGRAM main
