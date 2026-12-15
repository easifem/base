!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: BarycentricCoordTriangle with a name it does not support

PROGRAM main
USE GlobalData, ONLY: DFP
USE MappingUtility, ONLY: BarycentricCoordTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: xin(2, 2) = 0.25_DFP
REAL(DFP) :: ans(3, 2)

! the valid call leaves nonzero values in memory
ans = BarycentricCoordTriangle(xin, "UNIT")
CALL OK(ALL(ABS(ans(1, :) - 0.5_DFP) .LT. 1.0E-10_DFP), "UNIT")

ans = BarycentricCoordTriangle(xin, "X")
CALL OK(ALL(ans .EQ. 0.0_DFP), "other name gives zeros")
END PROGRAM main
