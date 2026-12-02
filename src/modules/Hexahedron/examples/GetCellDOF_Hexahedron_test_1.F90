!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing GetCellDOF_Hexahedron, number of hierarchical DOF
! inside a hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetCellDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: orders p, q, r give (p - 1) * (q - 1) * (r - 1)
BLOCK
  INTEGER(I4B) :: n

  n = GetCellDOF_Hexahedron(p=2_I4B, q=3_I4B, r=4_I4B)
  CALL OK(n .EQ. 6_I4B, "p=2, q=3, r=4: 6")
END BLOCK

! Test 2: one order p gives (p - 1)**3
BLOCK
  CALL OK(GetCellDOF_Hexahedron(p=3_I4B) .EQ. 8_I4B, "p=3: 8")
  CALL OK(GetCellDOF_Hexahedron(p=1_I4B) .EQ. 0_I4B, "p=1: 0")
END BLOCK

END PROGRAM main
