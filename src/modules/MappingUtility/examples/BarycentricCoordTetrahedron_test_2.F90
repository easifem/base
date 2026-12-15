!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: BarycentricCoordTetrahedron with a name it does not support

PROGRAM main
USE GlobalData, ONLY: DFP
USE MappingUtility, ONLY: BarycentricCoordTetrahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: xin(3, 2) = 0.25_DFP
REAL(DFP) :: ans(4, 2)

! the valid call leaves nonzero values in memory
ans = BarycentricCoordTetrahedron(xin, "UNIT")
CALL OK(ALL(ABS(ans - 0.25_DFP) .LT. 1.0E-10_DFP), "UNIT")

ans = BarycentricCoordTetrahedron(xin, "X")
CALL OK(ALL(ans .EQ. 0.0_DFP), "other name gives zeros")
END PROGRAM main
