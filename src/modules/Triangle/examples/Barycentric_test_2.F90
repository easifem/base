!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Barycentric coordinates in a triangle in 3D
!
! Description:
!   A triangle and some points in 2D are moved to 3D. The coordinates must
!   stay the same, also for a point above the plane of the triangle. Vertical
!   triangles and a triangle with zero area are also checked.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: Barycentric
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
TYPE(ReferenceTriangle_) :: ref2, ref3
REAL(DFP) :: xij(3, 3), xi(3)
INTEGER(I4B) :: ii

ref2 = ReferenceTriangle(nsd=2_I4B)
ref3 = ReferenceTriangle(nsd=3_I4B)
DO ii = 1, 3
  xij(:, ii) = To3D(tri(:, ii), 0.0_DFP)
END DO

! Test 1: same as in 2D
DO ii = 1, SIZE(pts, 2)
  xi = Barycentric(ref2, tri, pts(:, ii))
  CALL OK(ALL(ABS(Barycentric(ref3, xij, To3D(pts(:, ii), 0.0_DFP)) &
                  - xi) .LT. tol), "point in the plane")
  CALL OK(ALL(ABS(Barycentric(ref3, xij, To3D(pts(:, ii), 2.0_DFP)) &
                  - xi) .LT. tol), "point above the plane")
END DO

! Test 2: triangle in the plane x = 1
xij(1, :) = 1.0_DFP
xij(2, :) = [0.0_DFP, 1.0_DFP, 0.0_DFP]
xij(3, :) = [0.0_DFP, 0.0_DFP, 1.0_DFP]
xi = Barycentric(ref3, xij, [1.0_DFP, 0.25_DFP, 0.5_DFP])
CALL OK(ALL(ABS(xi - [0.25_DFP, 0.25_DFP, 0.5_DFP]) .LT. tol), &
        "vertical triangle")

! Test 3: zero area
xij = 1.0_DFP
xi = Barycentric(ref3, xij, [1.0_DFP, 0.25_DFP, 0.5_DFP])
CALL OK(ALL(xi .EQ. 0.0_DFP), "zero area: all coordinates are 0")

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
