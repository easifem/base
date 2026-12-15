!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: FromTriangle2Square_ near vertex 3, and the sizes written
!
! Description:
!   The check of the collapsed vertex 3 had no tolerance. A point that
!   differs from vertex 3 by round-off went to x = 3, outside the
!   square, instead of x = -1.

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: FromTriangle2Square_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP) :: eps, xb(2, 1), xu(2, 1), ans(2, 3)
INTEGER(I4B) :: nrow, ncol

eps = EPSILON(1.0_DFP)

! vertex 3 of the biunit triangle, (-1, 1), with round-off
xb(:, 1) = [-1.0_DFP + eps, 1.0_DFP - 0.5_DFP * eps]
ans = 9.0_DFP
CALL FromTriangle2Square_(xin=xb, ans=ans, from="B", to="B", nrow=nrow, &
                          ncol=ncol)
CALL OK(ABS(ans(1, 1) + 1.0_DFP) .LT. tol, "biunit: x = -1 near vertex 3")
CALL OK(nrow .EQ. 2_I4B .AND. ncol .EQ. 1_I4B, "biunit: nrow and ncol")
CALL OK(ALL(ans(:, 2:3) .EQ. 9.0_DFP), "extra columns are not changed")

! vertex 3 of the unit triangle, (0, 1), with round-off
xu(:, 1) = [eps, 1.0_DFP - 0.5_DFP * eps]
CALL FromTriangle2Square_(xin=xu, ans=ans, from="U", to="B")
CALL OK(ABS(ans(1, 1) + 1.0_DFP) .LT. tol, "unit: x = -1 near vertex 3")

! a point away from vertex 3 still uses the formula
xb(:, 1) = [0.0_DFP, -1.0_DFP]
CALL FromTriangle2Square_(xin=xb, ans=ans, from="B", to="B")
CALL OK(ABS(ans(1, 1)) .LT. tol, "formula away from vertex 3")

! unknown names write nothing
CALL FromTriangle2Square_(xin=xb, ans=ans, from="X", to="B", nrow=nrow, &
                          ncol=ncol)
CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, "unknown names")

END PROGRAM main
