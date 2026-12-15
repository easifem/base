!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: BarycentricCoordTriangle_ returns the size of the block written

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: BarycentricCoordTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP) :: xin(2, 2), ans(4, 3)
INTEGER(I4B) :: nrow, ncol

xin = RESHAPE([0.25_DFP, 0.5_DFP, 0.0_DFP, 0.0_DFP], [2_I4B, 2_I4B])

ans = 9.0_DFP
CALL BarycentricCoordTriangle_(xin=xin, refTriangle="UNIT", ans=ans, &
                               nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 3_I4B .AND. ncol .EQ. 2_I4B, "nrow and ncol")
CALL OK(ALL(ABS(ans(1:3, 1) - [0.25_DFP, 0.25_DFP, 0.5_DFP]) .LT. tol), &
        "first point")
CALL OK(ALL(ABS(ans(1:3, 2) - [1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
        "second point")
CALL OK(ALL(ans(4, :) .EQ. 9.0_DFP) .AND. ALL(ans(:, 3) .EQ. 9.0_DFP), &
        "rest is untouched")

CALL BarycentricCoordTriangle_(xin=xin, refTriangle="X", ans=ans, &
                               nrow=nrow, ncol=ncol)
CALL OK(nrow .EQ. 0_I4B .AND. ncol .EQ. 0_I4B, "unknown name")

END PROGRAM main
