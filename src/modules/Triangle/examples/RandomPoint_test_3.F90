!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: RandomPoint in a triangle in 3D
!
! Description:
!   A triangle in 2D is moved to 3D. For the same seed, the points in 3D must
!   be the points in 2D, moved with the triangle.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: RandomPoint
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: tri(2, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 4.0_DFP, 1.0_DFP, 1.5_DFP, 3.0_DFP], [2, 3])
INTEGER(I4B), PARAMETER :: n = 100
TYPE(ReferenceTriangle_) :: ref2, ref3
REAL(DFP) :: xij(3, 3), p2(3, n), p3(3, n)
INTEGER(I4B) :: ii

ref2 = ReferenceTriangle(nsd=2_I4B)
ref3 = ReferenceTriangle(nsd=3_I4B)
DO ii = 1, 3
  xij(:, ii) = To3D(tri(:, ii), 0.0_DFP)
END DO

p2 = RandomPoint(ref2, tri, n, seed=12345_I4B)
p3 = RandomPoint(ref3, xij, n, seed=12345_I4B)
DO ii = 1, n
  p2(:, ii) = To3D(p2(1:2, ii), 0.0_DFP)
END DO
CALL OK(ALL(ABS(p3 - p2) .LT. tol), "same points as in 2D")

p2 = p3
p3 = RandomPoint(ref3, xij, n, seed=12345_I4B)
CALL OK(ALL(p3 .EQ. p2), "same seed, same points")

p3 = RandomPoint(ref3, xij, n, seed=54321_I4B)
CALL OK(ANY(ABS(p3 - p2) .GT. tol), "other seed, other points")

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
