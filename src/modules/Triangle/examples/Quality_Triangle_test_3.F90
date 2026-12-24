!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: ScaledJacobian of a triangle
!
! Description:
!   Regression test of issue 1245. `Quality_Triangle` had no case for
!   `ScaledJacobian`, so the result was not set. The value is 1 for an
!   equilateral triangle, 0 for a flat one and negative for a clockwise one
!   in 2D. An unknown measure gives 0.

PROGRAM main
USE BaseType, ONLY: QualityMeasure
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: Quality_Triangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: s3 = SQRT(3.0_DFP)
REAL(DFP), PARAMETER :: q_right = SQRT(2.0_DFP / 3.0_DFP)
REAL(DFP), PARAMETER :: equi(2, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.5_DFP, 0.5_DFP * s3], [2, 3])
REAL(DFP), PARAMETER :: right(2, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 3])
! the angles are 90, 60 and 30 degrees
REAL(DFP), PARAMETER :: half(2, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, s3], [2, 3])
REAL(DFP), PARAMETER :: flat(2, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 3.0_DFP, 0.0_DFP], [2, 3])
REAL(DFP), PARAMETER :: twoSame(2, 3) = RESHAPE( &
  [1.0_DFP, 1.0_DFP, 1.0_DFP, 1.0_DFP, 3.0_DFP, 0.0_DFP], [2, 3])
INTEGER(I4B), PARAMETER :: clockwise(3) = [1, 3, 2]
INTEGER(I4B) :: ii

! Test 1: 2D
CALL Check(Q2(equi), 1.0_DFP, "2D: equilateral")
CALL Check(Q2(right), q_right, "2D: right, equal legs")
CALL Check(Q2(half), 1.0_DFP / s3, "2D: smallest angle 30 degrees")
CALL Check(Q2(right(:, clockwise)), -q_right, "2D: clockwise")
CALL Check(Q2(flat), 0.0_DFP, "2D: flat")
CALL Check(Q2(twoSame), 0.0_DFP, "2D: two equal vertices")

! Test 2: size and first vertex do not matter
CALL Check(Q2(1.0E-6_DFP * right), q_right, "2D: small triangle")
DO ii = 1, 2
  CALL Check(Q2(CSHIFT(half, ii, dim=2)), 1.0_DFP / s3, &
             "2D: other first vertex")
END DO

! Test 3: 3D, the value is never negative
CALL Check(Q3(equi), 1.0_DFP, "3D: equilateral")
CALL Check(Q3(right), q_right, "3D: right, equal legs")
CALL Check(Q3(half), 1.0_DFP / s3, "3D: smallest angle 30 degrees")
CALL Check(Q3(right(:, clockwise)), q_right, "3D: clockwise")
CALL Check(Q3(flat), 0.0_DFP, "3D: flat")
CALL Check(Q3(twoSame), 0.0_DFP, "3D: two equal vertices")

! Test 4: unknown measure
CALL Check(Quality_Triangle(ReferenceTriangle(nsd=2_I4B), right, -1_I4B), &
           0.0_DFP, "unknown measure")

CONTAINS

SUBROUTINE Check(val, expected, msg)
  REAL(DFP), INTENT(IN) :: val, expected
  CHARACTER(*), INTENT(IN) :: msg
  CALL OK(ABS(val - expected) .LT. tol, msg)
END SUBROUTINE Check

FUNCTION Q2(xij) RESULT(ans)
  REAL(DFP), INTENT(IN) :: xij(2, 3)
  REAL(DFP) :: ans
  TYPE(ReferenceTriangle_) :: ref

  ref = ReferenceTriangle(nsd=2_I4B)
  ans = Quality_Triangle(ref, xij, QualityMeasure%ScaledJacobian)
END FUNCTION Q2

! put the triangle in the vertical plane x = 1
FUNCTION Q3(xij) RESULT(ans)
  REAL(DFP), INTENT(IN) :: xij(2, 3)
  REAL(DFP) :: ans
  TYPE(ReferenceTriangle_) :: ref
  REAL(DFP) :: xyz(3, 3)

  ref = ReferenceTriangle(nsd=3_I4B)
  xyz(1, :) = 1.0_DFP
  xyz(2:3, :) = xij
  ans = Quality_Triangle(ref, xyz, QualityMeasure%ScaledJacobian)
END FUNCTION Q3

END PROGRAM main
