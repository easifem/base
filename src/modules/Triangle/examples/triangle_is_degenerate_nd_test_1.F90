!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing triangle_is_degenerate_nd

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Triangle_Method, ONLY: triangle_is_degenerate_nd
IMPLICIT NONE

REAL(DFP) :: t(3, 3)

! Test 1: distinct vertices
t(:, 1) = [0.0_DFP, 0.0_DFP, 0.0_DFP]
t(:, 2) = [1.0_DFP, 0.0_DFP, 0.0_DFP]
t(:, 3) = [0.0_DFP, 1.0_DFP, 1.0_DFP]
CALL OK(.NOT. triangle_is_degenerate_nd(3_I4B, t), "distinct vertices")

! Test 2: two equal vertices
t(:, 3) = t(:, 2)
CALL OK(triangle_is_degenerate_nd(3_I4B, t), "equal vertices")

END PROGRAM main
