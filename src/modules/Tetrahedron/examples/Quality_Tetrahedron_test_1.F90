!> author: Vikas Sharma, Ph.D.
! date: 2026-12-17
! summary: Quality measures of a tetrahedron (issue #221).
!
! Checks the members of `QualityMeasure` on a regular tetrahedron, the
! unit tetrahedron, a sliver, a flat tetrahedron, an inverted one and a
! tetrahedron with all vertices at one point.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferenceTetrahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceElement_Method, ONLY: ElementQuality
USE ReferenceTetrahedron_Method, ONLY: Quality_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: ReferenceTetrahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: pi = 3.14159265358979323846264338327950288_DFP
REAL(DFP), PARAMETER :: h = 0.05_DFP
TYPE(ReferenceTetrahedron_) :: ref
REAL(DFP) :: xij(3, 4), r2, r3, r6, surf

ref = ReferenceTetrahedron(nsd=3_I4B, domainName="UNIT")
r2 = SQRT(2.0_DFP)
r3 = SQRT(3.0_DFP)
r6 = SQRT(6.0_DFP)

! regular tetrahedron with edge length 2 * sqrt(2)
xij = RESHAPE([1.0_DFP, 1.0_DFP, 1.0_DFP, &
               -1.0_DFP, 1.0_DFP, -1.0_DFP, &
               1.0_DFP, -1.0_DFP, -1.0_DFP, &
               -1.0_DFP, -1.0_DFP, 1.0_DFP], [3, 4])
CALL check(QualityMeasure%area, 8.0_DFP / 3.0_DFP, "regular: area")
CALL check(QualityMeasure%maxAngle, ACOS(1.0_DFP / 3.0_DFP), &
           "regular: maxAngle")
CALL check(QualityMeasure%minAngle, ACOS(1.0_DFP / 3.0_DFP), &
           "regular: minAngle")
CALL check(QualityMeasure%AngleRatio, 1.0_DFP, "regular: AngleRatio")
CALL check(QualityMeasure%RadiusRatio, 1.0_DFP, "regular: RadiusRatio")
CALL check(QualityMeasure%EdgeRatio, 1.0_DFP, "regular: EdgeRatio")
CALL check(QualityMeasure%AspectRatio, 1.0_DFP, "regular: AspectRatio")
CALL check(QualityMeasure%ScaledJacobian, 1.0_DFP, &
           "regular: ScaledJacobian")

! unit tetrahedron
xij = ref%xij(1:3, 1:4)
surf = (3.0_DFP + r3) / 2.0_DFP
CALL check(QualityMeasure%area, 1.0_DFP / 6.0_DFP, "unit: area")
CALL check(QualityMeasure%maxAngle, pi / 2, "unit: maxAngle")
CALL check(QualityMeasure%minAngle, ACOS(1.0_DFP / r3), &
           "unit: minAngle")
CALL check(QualityMeasure%AngleRatio, &
           ACOS(1.0_DFP / r3) / ACOS(1.0_DFP / 3.0_DFP), &
           "unit: AngleRatio")
CALL check(QualityMeasure%RadiusRatio, r3 / surf, "unit: RadiusRatio")
CALL check(QualityMeasure%EdgeRatio, 1.0_DFP / r2, "unit: EdgeRatio")
CALL check(QualityMeasure%AspectRatio, r2 * surf / r6, &
           "unit: AspectRatio")
CALL check(QualityMeasure%Default, r2 * surf / r6, &
           "unit: Default is AspectRatio")
CALL check(QualityMeasure%ScaledJacobian, 1.0_DFP / r2, &
           "unit: ScaledJacobian")
CALL check(-1_I4B, 0.0_DFP, "unit: unknown measure gives 0")
CALL OK(ABS(ElementQuality(ref, xij, QualityMeasure%RadiusRatio) &
            - r3 / surf) < tol, "unit: ElementQuality agrees")

! unit tetrahedron with vertices 2 and 3 swapped: inverted
xij(:, 2) = ref%xij(1:3, 3)
xij(:, 3) = ref%xij(1:3, 2)
CALL check(QualityMeasure%ScaledJacobian, -1.0_DFP / r2, &
           "inverted: ScaledJacobian")
CALL check(QualityMeasure%area, 1.0_DFP / 6.0_DFP, "inverted: area")

! sliver: two crossing edges of length 2 at a distance 2 * h
xij = RESHAPE([1.0_DFP, 0.0_DFP, h, -1.0_DFP, 0.0_DFP, h, &
               0.0_DFP, 1.0_DFP, -h, 0.0_DFP, -1.0_DFP, -h], [3, 4])
CALL check(QualityMeasure%EdgeRatio, &
           SQRT(2.0_DFP + 4.0_DFP * h * h) / 2.0_DFP, "sliver: EdgeRatio")
CALL check(QualityMeasure%maxAngle, 2.0_DFP * ATAN(0.5_DFP / h), &
           "sliver: maxAngle")
CALL OK(Quality_Tetrahedron(ref, xij, QualityMeasure%AngleRatio) &
        < 0.2_DFP, "sliver: AngleRatio is small")

! flat tetrahedron: the corners of a unit square
xij = RESHAPE([0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, &
               1.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP], &
              [3, 4])
CALL check(QualityMeasure%area, 0.0_DFP, "flat: area")
CALL check(QualityMeasure%minAngle, 0.0_DFP, "flat: minAngle")
CALL check(QualityMeasure%maxAngle, pi, "flat: maxAngle")
CALL check(QualityMeasure%RadiusRatio, 0.0_DFP, "flat: RadiusRatio")
CALL check(QualityMeasure%ScaledJacobian, 0.0_DFP, &
           "flat: ScaledJacobian")
CALL OK(Quality_Tetrahedron(ref, xij, QualityMeasure%AspectRatio) &
        >= HUGE(1.0_DFP), "flat: AspectRatio is HUGE")

! all vertices at one point: no division by zero
xij = 1.0_DFP
CALL check(QualityMeasure%minAngle, 0.0_DFP, "point: minAngle")
CALL check(QualityMeasure%EdgeRatio, 0.0_DFP, "point: EdgeRatio")
CALL check(QualityMeasure%RadiusRatio, 0.0_DFP, "point: RadiusRatio")
CALL check(QualityMeasure%ScaledJacobian, 0.0_DFP, &
           "point: ScaledJacobian")

CONTAINS

SUBROUTINE check(measure, expected, msg)
  INTEGER(I4B), INTENT(IN) :: measure
  REAL(DFP), INTENT(IN) :: expected
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP) :: got

  got = Quality_Tetrahedron(ref, xij, measure)
  CALL OK(ABS(got - expected) < tol, msg)
END SUBROUTINE check

END PROGRAM main
