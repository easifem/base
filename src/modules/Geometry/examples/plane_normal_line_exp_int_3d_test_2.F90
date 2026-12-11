!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Degenerate input of plane_normal_line_exp_int_3d
!
! Description:
!   If the two points of the line coincide, or the normal of the plane
!   is zero, plane_normal_line_exp_int_3d returns ival = -1 and every
!   entry of pint is HUGE. It leaves the normal unchanged.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Plane_Method, ONLY: plane_normal_line_exp_int_3d
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: the normal is zero
BLOCK
  REAL(DFP) :: pp(3), normal(3), p1(3), p2(3), pint(3)
  INTEGER(I4B) :: ival
  pp = 0.0_DFP
  normal = 0.0_DFP
  p1 = [0.0_DFP, 0.0_DFP, -1.0_DFP]
  p2 = [0.0_DFP, 0.0_DFP, 1.0_DFP]
  ival = 100
  pint = 0.0_DFP
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  CALL OK(ival .EQ. -1_I4B, "zero normal: ival = -1")
  CALL OK(ALL(pint .EQ. HUGE(1.0_DFP)), "zero normal: pint = HUGE")
END BLOCK

! Test 2: the points of the line coincide
BLOCK
  REAL(DFP) :: pp(3), normal(3), p1(3), p2(3), pint(3)
  INTEGER(I4B) :: ival
  pp = 0.0_DFP
  normal = [0.0_DFP, 0.0_DFP, 2.0_DFP]
  p1 = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  p2 = p1
  ival = 100
  pint = 0.0_DFP
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  CALL OK(ival .EQ. -1_I4B, "p1 = p2: ival = -1")
  CALL OK(ALL(pint .EQ. HUGE(1.0_DFP)), "p1 = p2: pint = HUGE")
  CALL OK(normal(3) .EQ. 2.0_DFP, "p1 = p2: normal is unchanged")
END BLOCK

END PROGRAM main
