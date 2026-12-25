!> author: Vikas Sharma, Ph. D.
! date: 2026-12-25
! summary: Contains_Point_Triangle in 2D, edges and zero area
!
! Description:
!   Vertices and points on the edges belong to the triangle, for both
!   orientations and for a small triangle. A point just outside an edge
!   does not. A triangle with zero area contains no point.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: Contains_Point_Triangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tri(2, 3) = RESHAPE( &
  [0.1_DFP, 0.2_DFP, 4.3_DFP, 1.1_DFP, 1.7_DFP, 3.3_DFP], [2, 3])
REAL(DFP), PARAMETER :: flat(2, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP], [2, 3])
TYPE(ReferenceTriangle_) :: ref
REAL(DFP) :: point(2, 3)

ref = ReferenceTriangle(nsd=2_I4B)

! Test 1: both orientations and a small triangle
CALL CheckTriangle(tri, "counterclockwise")
CALL CheckTriangle(tri(:, [1, 3, 2]), "clockwise")
CALL CheckTriangle(1.0E-6_DFP * tri, "small")

! Test 2: zero area, vertices on a line
CALL OK(.NOT. Contains_Point_Triangle(ref, flat, &
                              [0.25_DFP, 0.25_DFP]), "flat, off the line")
CALL OK(.NOT. Contains_Point_Triangle(ref, flat, &
                              [0.5_DFP, 0.0_DFP]), "flat, on the line")

! Test 3: zero area, all vertices the same
point = 1.0_DFP
CALL OK(.NOT. Contains_Point_Triangle(ref, point, &
                              [1.0_DFP, 1.0_DFP]), "one point")

! Test 4: vertices on the line y = 3x, the area is only rounding error
BLOCK
  REAL(DFP), PARAMETER :: s(3) = [0.1_DFP, 0.7_DFP, 0.5_DFP]
  REAL(DFP) :: xij(2, 3)
  xij(1, :) = s
  xij(2, :) = 3.0_DFP * s
  CALL OK(.NOT. Contains_Point_Triangle(ref, xij, &
                              [0.25_DFP, 0.75_DFP]), "flat, inclined line")
END BLOCK

CONTAINS

SUBROUTINE CheckTriangle(xij, msg)
  REAL(DFP), INTENT(IN) :: xij(2, 3)
  CHARACTER(*), INTENT(IN) :: msg
  INTEGER(I4B), PARAMETER :: n = 10
  REAL(DFP), PARAMETER :: gap = 1.0E-3_DFP
  REAL(DFP) :: center(2), x(2), s
  INTEGER(I4B) :: ii, jj, kk

  center = SUM(xij, dim=2) / 3.0_DFP
  CALL OK(Contains_Point_Triangle(ref, xij, center), msg//": center")

  DO ii = 1, 3
    jj = MOD(ii, 3) + 1
    ! kk = 0 and kk = n are the vertices
    DO kk = 0, n
      s = REAL(kk, DFP) / REAL(n, DFP)
      x = (1.0_DFP - s) * xij(:, ii) + s * xij(:, jj)
      CALL OK(Contains_Point_Triangle(ref, xij, x), msg//": edge")
      ! move the point away from the center
      x = x + gap * (x - center)
      CALL OK(.NOT. Contains_Point_Triangle(ref, xij, x), &
              msg//": outside")
    END DO
  END DO
END SUBROUTINE CheckTriangle

END PROGRAM main
