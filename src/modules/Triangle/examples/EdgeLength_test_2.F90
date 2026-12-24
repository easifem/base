!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: EdgeLength of triangles in 3D
!
! Description:
!   Regression test of issue 1244. The routine ignored z for nsd = 3. Three
!   triangles in 2D are moved to 3D. The edge lengths must stay the same.
!   They are also checked for a right triangle in the plane y = 0.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: EdgeLength
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP

! an acute, an obtuse and a right triangle in 2D
REAL(DFP), PARAMETER :: tri(2, 3, 3) = RESHAPE( &
  [0.0_DFP, 0.0_DFP, 4.0_DFP, 1.0_DFP, 1.5_DFP, 3.0_DFP, &
   0.0_DFP, 0.0_DFP, 4.0_DFP, 0.0_DFP, 5.0_DFP, 1.0_DFP, &
   0.0_DFP, 0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP], [2, 3, 3])
CHARACTER(6), PARAMETER :: names(3) = ["acute ", "obtuse", "right "]
TYPE(ReferenceTriangle_) :: ref2, ref3
REAL(DFP) :: xij(3, 3)
INTEGER(I4B) :: ii, jj

ref2 = ReferenceTriangle(nsd=2_I4B)
ref3 = ReferenceTriangle(nsd=3_I4B)

! Test 1: the legs of the right triangle have the length 1
xij = 0.0_DFP
xij(1, 2) = 1.0_DFP
xij(3, 3) = 1.0_DFP
CALL OK(ALL(ABS(EdgeLength(ref3, xij) - &
                [1.0_DFP, SQRT(2.0_DFP), 1.0_DFP]) .LT. tol), "plane y = 0")

! Test 2: same as in 2D
DO ii = 1, SIZE(names)
  DO jj = 1, 3
    xij(:, jj) = To3D(tri(:, jj, ii))
  END DO
  CALL OK(ALL(ABS(EdgeLength(ref3, xij) - &
                  EdgeLength(ref2, tri(:, :, ii))) .LT. tol), names(ii))
END DO

CONTAINS

! move a point of the plane to 3D: a rotation and a translation, so all
! lengths stay the same
PURE FUNCTION To3D(x) RESULT(ans)
  REAL(DFP), INTENT(IN) :: x(2)
  REAL(DFP) :: ans(3)
  REAL(DFP), PARAMETER :: e1(3) = [2.0_DFP, -1.0_DFP, 2.0_DFP] / 3.0_DFP
  REAL(DFP), PARAMETER :: e2(3) = [2.0_DFP, 2.0_DFP, -1.0_DFP] / 3.0_DFP
  REAL(DFP), PARAMETER :: shift(3) = [0.5_DFP, -2.0_DFP, 3.0_DFP]

  ans = shift + x(1) * e1 + x(2) * e2
END FUNCTION To3D

END PROGRAM main
