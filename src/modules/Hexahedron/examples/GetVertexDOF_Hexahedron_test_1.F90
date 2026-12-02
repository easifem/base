!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing GetVertexDOF_Hexahedron, number of vertex DOF

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetVertexDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: a hexahedron has 8 vertices, one DOF each
BLOCK
  CALL OK(GetVertexDOF_Hexahedron() .EQ. 8_I4B, "8 vertex DOF")
END BLOCK

END PROGRAM main
