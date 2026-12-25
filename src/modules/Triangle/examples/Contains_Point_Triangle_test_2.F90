!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Contains_Point_Triangle in 3D
!
! Description:
!   A triangle and some points in 2D are moved to 3D. The result must stay
!   the same in the plane of the triangle. A point above or below the plane
!   is not in the triangle. Vertices and edges belong to the triangle.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE ReferenceTriangle_Method, ONLY: Contains_Point_Triangle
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
REAL(DFP) :: xij(3, 3)
INTEGER(I4B) :: ii, jj
LOGICAL(LGT) :: isin

ref2 = ReferenceTriangle(nsd=2_I4B)
ref3 = ReferenceTriangle(nsd=3_I4B)
DO ii = 1, 3
  xij(:, ii) = To3D(tri(:, ii), 0.0_DFP)
END DO

! Test 1: same as in 2D
DO ii = 1, SIZE(pts, 2)
  isin = Contains_Point_Triangle(ref2, tri, pts(:, ii))
  CALL OK(Contains_Point_Triangle(ref3, xij, To3D(pts(:, ii), 0.0_DFP)) &
          .EQV. isin, "point in the plane")
END DO

! Test 2: points off the plane
CALL OK(.NOT. Contains_Point_Triangle(ref3, xij, &
                                      To3D(pts(:, 1), 0.01_DFP)), "above")
CALL OK(.NOT. Contains_Point_Triangle(ref3, xij, &
                                      To3D(pts(:, 1), -0.01_DFP)), "below")

! Test 3: vertices and midpoints of the edges
DO ii = 1, 3
  jj = MOD(ii, 3) + 1
  CALL OK(Contains_Point_Triangle(ref3, xij, xij(:, ii)), "vertex")
  CALL OK(Contains_Point_Triangle(ref3, xij, &
                    0.5_DFP * (xij(:, ii) + xij(:, jj))), "edge midpoint")
END DO

! Test 4: the result does not depend on the size of the triangle
CALL OK(Contains_Point_Triangle(ref3, 1.0E-6_DFP * xij, &
          1.0E-6_DFP * To3D(pts(:, 1), 0.0_DFP)), "small triangle, inside")
CALL OK(.NOT. Contains_Point_Triangle(ref3, 1.0E-6_DFP * xij, &
          1.0E-6_DFP * To3D(pts(:, 1), 0.01_DFP)), "small triangle, above")

! Test 5: zero area
xij = 1.0_DFP
CALL OK(.NOT. Contains_Point_Triangle(ref3, xij, [1.0_DFP, 1.0_DFP, &
                                               1.0_DFP]), "zero area")

! Test 6: the coordinates of a reference triangle have 2 rows, also for
! nsd = 3
CALL OK(SIZE(ref3%xij, 1) .EQ. 2, "reference triangle: 2 rows")
CALL OK(Contains_Point_Triangle(ref3, ref3%xij, &
                                Centroid3D(ref3%xij)), &
        "reference triangle: centroid")
CALL OK(.NOT. Contains_Point_Triangle(ref3, ref3%xij, &
                                      Centroid3D(ref3%xij) &
                                      + [0.0_DFP, 0.0_DFP, 0.1_DFP]), &
        "reference triangle: above")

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

! centroid of a triangle in the plane z = 0
PURE FUNCTION Centroid3D(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(:, :)
  REAL(DFP) :: ans(3)

  ans(1:2) = SUM(x(1:2, 1:3), dim=2) / 3.0_DFP
  ans(3) = 0.0_DFP
END FUNCTION Centroid3D

END PROGRAM main
