!> author: Vikas Sharma, Ph.D.
! date: 2026-12-07
! summary: Point-and-line intersection with points off the line and
! with a slanted line.
!
! The line through (0,1) and (1,1) is y = 1. The point (5,-1) is
! off it. The line through (0,0) and (3,1) is y = x/3. The point
! (0.3,0.1) lies on it, up to rounding.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Line_Method, ONLY: lines_exp_int_2d
USE Test_Method, ONLY: OK
IMPLICIT NONE
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: q1(2), q2(2)

q1 = [0.0_DFP, 1.0_DFP]
q2 = [1.0_DFP, 1.0_DFP]

! Test 1: first line is the point (5,-1), off the line y = 1
BLOCK
  REAL(DFP) :: p(2), pt(2)
  INTEGER(I4B) :: ival
  pt = [5.0_DFP, -1.0_DFP]
  CALL lines_exp_int_2d(pt, pt, q1, q2, ival, p)
  CALL OK(ival == 0, "Point (5,-1) off y = 1: no intersection")
END BLOCK

! Test 2: second line is the point (5,-1), off the line y = 1
BLOCK
  REAL(DFP) :: p(2), pt(2)
  INTEGER(I4B) :: ival
  pt = [5.0_DFP, -1.0_DFP]
  CALL lines_exp_int_2d(q1, q2, pt, pt, ival, p)
  CALL OK(ival == 0, "Line y = 1 and point (5,-1): no intersection")
END BLOCK

! Test 3: point on a slanted line, inexact in binary
BLOCK
  REAL(DFP) :: p(2), pt(2)
  INTEGER(I4B) :: ival
  pt = [0.3_DFP, 0.1_DFP]
  CALL lines_exp_int_2d(pt, pt, [0.0_DFP, 0.0_DFP], [3.0_DFP, 1.0_DFP], &
                        ival, p)
  CALL OK(ival == 1, "Point on y = x/3: one intersection")
  CALL OK(MAXVAL(ABS(p - pt)) < tol, "Intersection is the point")
END BLOCK

! Test 4: point just off a slanted line
BLOCK
  REAL(DFP) :: p(2), pt(2)
  INTEGER(I4B) :: ival
  pt = [0.3_DFP, 0.1001_DFP]
  CALL lines_exp_int_2d([0.0_DFP, 0.0_DFP], [3.0_DFP, 1.0_DFP], pt, pt, &
                        ival, p)
  CALL OK(ival == 0, "Point off y = x/3: no intersection")
END BLOCK

END PROGRAM main
