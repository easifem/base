!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Lines parallel to a plane up to round-off
!
! Description:
!   plane_normal_line_exp_int_3d allows for round-off when it checks
!   whether the line is parallel to the plane or lies in it. The plane
!   is x + y + z = 0. The direction [1, -0.5, -0.5] is parallel to it.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Plane_Method, ONLY: plane_normal_line_exp_int_3d
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: pp(3) = 0.0_DFP
REAL(DFP), PARAMETER :: normal(3) = 1.0_DFP
REAL(DFP), PARAMETER :: dir(3) = [1.0_DFP, -0.5_DFP, -0.5_DFP]
REAL(DFP) :: p1(3), p2(3), pint(3)
INTEGER(I4B) :: ival, ii
LOGICAL :: inPlane, samePoint, isParallel

! Test 1: lines in the plane, and lines parallel to the plane
inPlane = .TRUE.
samePoint = .TRUE.
isParallel = .TRUE.

DO ii = 1, 50
  p1 = [0.1_DFP, 0.2_DFP, -0.3_DFP]
  p2 = p1 + (0.1_DFP * ii) * dir
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  inPlane = inPlane .AND. ival .EQ. 2_I4B
  samePoint = samePoint .AND. ALL(ABS(pint - p1) .LT. 1.0E-12_DFP)

  p1(3) = p1(3) + 1.0_DFP
  p2 = p1 + (0.1_DFP * ii) * dir
  CALL plane_normal_line_exp_int_3d(pp, normal, p1, p2, ival, pint)
  isParallel = isParallel .AND. ival .EQ. 0_I4B
END DO

CALL OK(inPlane, "line in the plane: ival = 2")
CALL OK(samePoint, "line in the plane: pint = p1")
CALL OK(isParallel, "line parallel to the plane: ival = 0")

! Test 2: a line with a very small slope still crosses the plane
p1 = [0.0_DFP, 0.0_DFP, -1.0E-10_DFP]
p2 = [1.0_DFP, 0.0_DFP, 1.0E-10_DFP]
CALL plane_normal_line_exp_int_3d(pp, [0.0_DFP, 0.0_DFP, 1.0_DFP], p1, &
                                  p2, ival, pint)
CALL OK(ival .EQ. 1_I4B, "small slope: ival = 1")
CALL OK(ABS(pint(1) - 0.5_DFP) .LT. 1.0E-5_DFP, "small slope: pint")

END PROGRAM main
