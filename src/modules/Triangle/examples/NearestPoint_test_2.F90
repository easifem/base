!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: NearestPoint and DistanceFromPoint in 3D
!
! Description:
!   A triangle and some points in 2D are moved to 3D. The nearest point of
!   the edges must move with the triangle. A height `h` above the plane
!   changes the distance `d` to `SQRT(d**2 + h**2)`.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: DistanceFromPoint
USE ReferenceTriangle_Method, ONLY: NearestPoint
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: tri(2, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 4.0_DFP, 1.0_DFP, 1.5_DFP, 3.0_DFP], [2, 3])
! one point inside, one on each side of the triangle
REAL(DFP), PARAMETER :: pts(2, 4) = RESHAPE( &
  [2.0_DFP, 1.5_DFP, 2.0_DFP, -1.0_DFP, &
   4.0_DFP, 3.0_DFP, -1.0_DFP, 2.0_DFP], [2, 4])
REAL(DFP), PARAMETER :: h(2) = [0.0_DFP, 2.0_DFP]
TYPE(ReferenceTriangle_) :: ref2, ref3
REAL(DFP) :: xij(3, 3), x(3), xn2(2), xn3(3), dist2, dist3
INTEGER(I4B) :: ii, jj

ref2 = ReferenceTriangle(nsd=2_I4B)
ref3 = ReferenceTriangle(nsd=3_I4B)
DO ii = 1, 3
  xij(:, ii) = To3D(tri(:, ii), 0.0_DFP)
END DO

! Test 1: same as in 2D
DO ii = 1, SIZE(pts, 2)
  CALL NearestPoint(ref2, tri, pts(:, ii), xn2, dist2)
  DO jj = 1, SIZE(h)
    x = To3D(pts(:, ii), h(jj))
    CALL NearestPoint(ref3, xij, x, xn3, dist3)
    CALL OK(ALL(ABS(xn3 - To3D(xn2, 0.0_DFP)) .LT. tol), "nearest point")
    CALL OK(ABS(dist3 - SQRT(dist2**2 + h(jj)**2)) .LT. tol, "distance")
    CALL OK(ABS(DistanceFromPoint(ref3, xij, x) - dist3) .LT. tol, &
            "DistanceFromPoint")
  END DO
END DO

! Test 2: three equal vertices
xij = 1.0_DFP
CALL NearestPoint(ref3, xij, [1.0_DFP, 1.0_DFP, 3.0_DFP], xn3, dist3)
CALL OK(ALL(xn3 .EQ. 1.0_DFP), "point: nearest point")
CALL OK(ABS(dist3 - 2.0_DFP) .LT. tol, "point: distance")

CONTAINS

! move a point of the plane to 3D: a rotation and a translation, so all
! lengths stay the same; `h` is the height above the triangle
PURE FUNCTION To3D(x, h) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(2), h
  REAL(DFP) :: ans(3)
  REAL(DFP), PARAMETER :: e1(3) = [2.0_DFP, -1.0_DFP, 2.0_DFP] / 3.0_DFP
  REAL(DFP), PARAMETER :: e2(3) = [2.0_DFP, 2.0_DFP, -1.0_DFP] / 3.0_DFP
  REAL(DFP), PARAMETER :: e3(3) = [-1.0_DFP, 2.0_DFP, 2.0_DFP] / 3.0_DFP
  REAL(DFP), PARAMETER :: shift(3) = [0.5_DFP, -2.0_DFP, 3.0_DFP]

  ans = shift + x(1) * e1 + x(2) * e2 + h * e3
END FUNCTION To3D

END PROGRAM main
