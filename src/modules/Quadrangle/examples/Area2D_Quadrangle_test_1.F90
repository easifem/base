!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: Testing Area2D_Quadrangle for a rectangle, in both orientations

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferenceQuadrangle_Method, ONLY: Area2D_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-11_DFP
REAL(DFP) :: q(2, 4), area

q = RESHAPE([0.0_DFP, 0.0_DFP, 2.0_DFP, 0.0_DFP, &
             2.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP], [2, 4])

! Test 1: counterclockwise vertices give a positive area
CALL Area2D_Quadrangle(q, area)
CALL OK(ABS(area - 2.0_DFP) .LT. tol, "counterclockwise rectangle")

! Test 2: clockwise vertices give a negative area
CALL Area2D_Quadrangle(q(:, 4:1:-1), area)
CALL OK(ABS(area + 2.0_DFP) .LT. tol, "clockwise rectangle")
END PROGRAM main
