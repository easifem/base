!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Intersection of a plane (normal form) and a line in 3D
!
! Description:
!   Checks plane_normal_line_exp_int_3d for a line that crosses the
!   plane, a crossing outside the segment p1-p2, an oblique plane, a
!   line parallel to the plane, and a line that lies in the plane.
!   Also checks that the normal is scaled to unit length on return.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Plane_Method, ONLY: plane_normal_line_exp_int_3d
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: line crosses the plane z = 0 inside the segment
BLOCK
  REAL(DFP) :: pp(3), normal(3), p1(3), p2(3), pint(3)
  INTEGER(I4B) :: ival
  pp = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  normal = [0.0_DFP, 0.0_DFP, 2.0_DFP]
  p1 = [1.0_DFP, 2.0_DFP, -1.0_DFP]
  p2 = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  CALL OK(ival .EQ. 1_I4B, "crossing: ival = 1")
  CALL OK(ALL(ABS(pint - [1.0_DFP, 2.0_DFP, 0.0_DFP]) .LT. tol), &
          "crossing: pint = (1, 2, 0)")
  CALL OK(ALL(ABS(normal - [0.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
          "crossing: normal scaled to unit length")
END BLOCK

! Test 2: the line is infinite; the crossing may lie outside p1-p2
BLOCK
  REAL(DFP) :: pp(3), normal(3), p1(3), p2(3), pint(3)
  INTEGER(I4B) :: ival
  pp = [5.0_DFP, -3.0_DFP, 0.0_DFP]
  normal = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  p1 = [1.0_DFP, 2.0_DFP, 1.0_DFP]
  p2 = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  CALL OK(ival .EQ. 1_I4B, "outside segment: ival = 1")
  CALL OK(ALL(ABS(pint - [1.0_DFP, 2.0_DFP, 0.0_DFP]) .LT. tol), &
          "outside segment: pint = (1, 2, 0)")
END BLOCK

! Test 3: oblique plane x + y + z = 3 and the line x = y = z
BLOCK
  REAL(DFP) :: pp(3), normal(3), p1(3), p2(3), pint(3)
  INTEGER(I4B) :: ival
  pp = [3.0_DFP, 0.0_DFP, 0.0_DFP]
  normal = [1.0_DFP, 1.0_DFP, 1.0_DFP]
  p1 = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  p2 = [2.0_DFP, 2.0_DFP, 2.0_DFP]
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  CALL OK(ival .EQ. 1_I4B, "oblique: ival = 1")
  CALL OK(ALL(ABS(pint - [1.0_DFP, 1.0_DFP, 1.0_DFP]) .LT. tol), &
          "oblique: pint = (1, 1, 1)")
END BLOCK

! Test 4: line parallel to the plane z = 0, at z = 1
BLOCK
  REAL(DFP) :: pp(3), normal(3), p1(3), p2(3), pint(3)
  INTEGER(I4B) :: ival
  pp = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  normal = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  p1 = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  p2 = [1.0_DFP, 0.0_DFP, 1.0_DFP]
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  CALL OK(ival .EQ. 0_I4B, "parallel: ival = 0")
  CALL OK(ALL(pint .EQ. HUGE(1.0_DFP)), "parallel: pint = HUGE")
END BLOCK

! Test 5: line lies in the plane z = 0
BLOCK
  REAL(DFP) :: pp(3), normal(3), p1(3), p2(3), pint(3)
  INTEGER(I4B) :: ival
  pp = [0.0_DFP, 0.0_DFP, 0.0_DFP]
  normal = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  p1 = [2.0_DFP, 3.0_DFP, 0.0_DFP]
  p2 = [3.0_DFP, 4.0_DFP, 0.0_DFP]
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  CALL OK(ival .EQ. 2_I4B, "in plane: ival = 2")
  CALL OK(ALL(ABS(pint - p1) .LT. tol), "in plane: pint = p1")
END BLOCK

END PROGRAM main
! ok 1 - crossing: ival = 1
! ok 2 - crossing: pint = (1, 2, 0)
! ok 3 - crossing: normal scaled to unit length
! ok 4 - outside segment: ival = 1
! ok 5 - outside segment: pint = (1, 2, 0)
! ok 6 - oblique: ival = 1
! ok 7 - oblique: pint = (1, 1, 1)
! ok 8 - parallel: ival = 0
! ok 9 - parallel: pint = HUGE
! ok 10 - in plane: ival = 2
! ok 11 - in plane: pint = p1
