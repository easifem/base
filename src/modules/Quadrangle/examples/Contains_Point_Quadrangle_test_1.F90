!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Contains_Point_Quadrangle for a convex quadrangle in 2D and 3D
!
! Description:
!   Vertices and points on the edges belong to the quadrangle, for both
!   orientations. Points just outside an edge do not. In 3D, the point
!   must also be in the plane of the quadrangle.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceQuadrangle_Method, ONLY: Contains_Point_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: quad(2, 4) = RESHAPE( &
  [0.1_DFP, 0.2_DFP, 4.3_DFP, 1.1_DFP, &
   3.7_DFP, 3.3_DFP, 0.4_DFP, 2.5_DFP], [2, 4])

TYPE(ReferenceQuadrangle_) :: ref2, ref3

ref2 = ReferenceQuadrangle(nsd=2_I4B)
ref3 = ReferenceQuadrangle(nsd=3_I4B)

CALL CheckQuadrangle(quad, "counterclockwise")
CALL CheckQuadrangle(quad(:, [4, 3, 2, 1]), "clockwise")

CONTAINS

SUBROUTINE CheckQuadrangle(xij, msg)
  REAL(DFP), INTENT(IN) :: xij(2, 4)
  !! vertex coordinates
  CHARACTER(*), INTENT(IN) :: msg
  !! name of the quadrangle
  INTEGER(I4B), PARAMETER :: n = 5
  REAL(DFP), PARAMETER :: gap = 1.0E-3_DFP
  REAL(DFP) :: center(2), x(2), s, xij3(3, 4), y(3)
  INTEGER(I4B) :: ii, jj, kk

  center = SUM(xij, dim=2) / 4.0_DFP
  DO ii = 1, 4
    xij3(:, ii) = To3D(xij(:, ii))
  END DO

  CALL Check(xij, center, .TRUE., msg//": center")

  DO ii = 1, 4
    jj = MOD(ii, 4) + 1
    ! kk = 0 is a vertex
    DO kk = 0, n - 1
      s = REAL(kk, DFP) / REAL(n, DFP)
      x = (1.0_DFP - s) * xij(:, ii) + s * xij(:, jj)
      CALL Check(xij, x, .TRUE., msg//": edge")
      ! towards the center
      CALL Check(xij, x - gap * (x - center), .TRUE., &
                 msg//": inside")
      ! away from the center
      CALL Check(xij, x + gap * (x - center), .FALSE., &
                 msg//": outside")
    END DO
  END DO

  ! off the plane of the quadrangle
  y = To3D(center)
  y(3) = y(3) + gap
  CALL OK(.NOT. Contains_Point_Quadrangle(ref3, xij3, y), &
          msg//": 3D, off the plane")
END SUBROUTINE CheckQuadrangle

! Checks the point x in 2D, and in 3D on an inclined plane
SUBROUTINE Check(xij, x, want, msg)
  REAL(DFP), INTENT(IN) :: xij(2, 4)
  !! vertex coordinates
  REAL(DFP), INTENT(IN) :: x(2)
  !! point to test
  LOGICAL, INTENT(IN) :: want
  !! expected result
  CHARACTER(*), INTENT(IN) :: msg
  !! message of the check
  REAL(DFP) :: xij3(3, 4)
  INTEGER(I4B) :: ii

  DO ii = 1, 4
    xij3(:, ii) = To3D(xij(:, ii))
  END DO
  CALL OK(Contains_Point_Quadrangle(ref2, xij, x) .EQV. want, &
          msg//", 2D")
  CALL OK(Contains_Point_Quadrangle(ref3, xij3, To3D(x)) .EQV. want, &
          msg//", 3D")
END SUBROUTINE Check

! The point of an inclined plane above x
PURE FUNCTION To3D(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(2)
  !! point in 2D
  REAL(DFP) :: ans(3)
  !! point in 3D

  ans(1:2) = x
  ans(3) = 0.7_DFP + 0.3_DFP * x(1) - 1.2_DFP * x(2)
END FUNCTION To3D

END PROGRAM main
