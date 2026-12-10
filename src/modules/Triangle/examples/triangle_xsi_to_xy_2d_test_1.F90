!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing triangle_xsi_to_xy_2d

PROGRAM main
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Triangle_Method, ONLY: triangle_barycentric_2d
USE Triangle_Method, ONLY: triangle_xsi_to_xy_2d
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: t(2, 3), p(2)

t(:, 1) = [1.0_DFP, 1.0_DFP]
t(:, 2) = [3.0_DFP, 1.5_DFP]
t(:, 3) = [0.5_DFP, 4.0_DFP]

! Test 1: equal weights give the centroid
p = triangle_xsi_to_xy_2d(t, SPREAD(1.0_DFP / 3.0_DFP, 1, 3))
CALL OK(MAXVAL(ABS(p - SUM(t, dim=2) / 3.0_DFP)) .LT. tol, "centroid")

! Test 2: it is the inverse of triangle_barycentric_2d
p = [1.2_DFP, 1.7_DFP]
CALL OK(MAXVAL(ABS(triangle_xsi_to_xy_2d(t, &
                                  triangle_barycentric_2d(t, p)) - p)) &
        .LT. tol, "inverse of triangle_barycentric_2d")

END PROGRAM main
