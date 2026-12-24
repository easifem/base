!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: CircumCircle, CircumRadius, Diameter, Orthocenter in 3D
!
! Description:
!   Regression test of issue 1244. The routines ignored z for nsd = 3. Three
!   triangles in 2D are moved to 3D. The radius and the diameter must stay
!   the same, and the points must move with the triangle. The results for
!   three vertices on a line must be the same as in 2D.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: CircumCircle
USE ReferenceTriangle_Method, ONLY: CircumRadius
USE ReferenceTriangle_Method, ONLY: Diameter
USE ReferenceTriangle_Method, ONLY: Orthocenter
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
REAL(DFP) :: xij(3, 3), c2(4), c3(4), p2(3)
INTEGER(I4B) :: ii, jj

ref2 = ReferenceTriangle(nsd=2_I4B)
ref3 = ReferenceTriangle(nsd=3_I4B)

! Test 1: same as in 2D
DO ii = 1, SIZE(names)
  DO jj = 1, 3
    xij(:, jj) = To3D(tri(:, jj, ii))
  END DO
  c2 = CircumCircle(ref2, tri(:, :, ii))
  c3 = CircumCircle(ref3, xij)
  CALL OK(ABS(c3(1) - c2(1)) .LT. tol, names(ii)//": CircumCircle, radius")
  CALL OK(ALL(ABS(c3(2:4) - To3D(c2(2:3))) .LT. tol), &
          names(ii)//": CircumCircle, centre")
  CALL OK(ABS(CircumRadius(ref3, xij) - c2(1)) .LT. tol, &
          names(ii)//": CircumRadius")
  CALL OK(ABS(Diameter(ref3, xij) - Diameter(ref2, tri(:, :, ii))) &
          .LT. tol, names(ii)//": Diameter")
  p2 = Orthocenter(ref2, tri(:, :, ii))
  CALL OK(ALL(ABS(Orthocenter(ref3, xij) - To3D(p2(1:2))) .LT. 10 * tol), &
          names(ii)//": Orthocenter")
END DO

! Test 2: three vertices on a line parallel to z
xij = 1.0_DFP
xij(3, :) = [0.0_DFP, 1.0_DFP, 3.0_DFP]
CALL OK(CircumRadius(ref3, xij) .EQ. -1.0_DFP, "line: CircumRadius is -1")
CALL OK(ALL(CircumCircle(ref3, xij) .EQ. &
            [-1.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP]), "line: CircumCircle")
CALL OK(ABS(Diameter(ref3, xij) - 3.0_DFP) .LT. tol, &
        "line: Diameter is the longest edge")
CALL OK(ALL(Orthocenter(ref3, xij) .EQ. HUGE(1.0_DFP)), &
        "line: Orthocenter is HUGE")

! Test 3: two equal vertices
xij(3, :) = [0.0_DFP, 0.0_DFP, 3.0_DFP]
CALL OK(ABS(Diameter(ref3, xij) - 3.0_DFP) .LT. tol, &
        "two equal vertices: Diameter is the longest edge")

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
