!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing triangle_orientation_2d

PROGRAM main
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Triangle_Method, ONLY: triangle_orientation_2d
IMPLICIT NONE

REAL(DFP) :: t(2, 3)

! Test 1: counterclockwise vertices give 0
t(:, 1) = [0.0_DFP, 0.0_DFP]
t(:, 2) = [1.0_DFP, 0.0_DFP]
t(:, 3) = [0.0_DFP, 1.0_DFP]
CALL OK(triangle_orientation_2d(t) .EQ. 0, "counterclockwise")

! Test 2: clockwise vertices give 1
CALL OK(triangle_orientation_2d(t(:, [1, 3, 2])) .EQ. 1, "clockwise")

! Test 3: distinct collinear vertices give 2
t(:, 3) = [2.0_DFP, 0.0_DFP]
CALL OK(triangle_orientation_2d(t) .EQ. 2, "collinear")

! Test 4: coincident vertices give 3
t(:, 3) = t(:, 1)
CALL OK(triangle_orientation_2d(t) .EQ. 3, "coincident")

END PROGRAM main
