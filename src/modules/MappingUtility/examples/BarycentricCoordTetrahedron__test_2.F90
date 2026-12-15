!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: BarycentricCoordTetrahedron_ with a name it does not support

PROGRAM main
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE MappingUtility, ONLY: BarycentricCoordTetrahedron_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: xin(3, 2) = 0.25_DFP
REAL(DFP), PARAMETER :: guard = -100.0_DFP
REAL(DFP) :: ans(4, 2)
INTEGER(I4B) :: nrow, ncol

ans = guard
nrow = -1
ncol = -1
CALL BarycentricCoordTetrahedron_(xin, "X", ans, nrow, ncol)
CALL OK(nrow .EQ. 0 .AND. ncol .EQ. 0, "nrow and ncol are 0")
CALL OK(ALL(ans .EQ. guard), "ans is not changed")
END PROGRAM main
