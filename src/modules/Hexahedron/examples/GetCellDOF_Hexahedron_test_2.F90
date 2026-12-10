!> author: Vikas Sharma, Ph.D.
! date: 2026-12-10
! summary: Testing GetCellDOF_Hexahedron with order 0, the result is 0

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetCellDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: order 0 in all directions
BLOCK
  CALL OK(GetCellDOF_Hexahedron(p=0_I4B) .EQ. 0_I4B, "p=0: 0")
END BLOCK

! Test 2: order 0 in some directions
BLOCK
  INTEGER(I4B) :: n

  n = GetCellDOF_Hexahedron(p=0_I4B, q=3_I4B, r=3_I4B)
  CALL OK(n .EQ. 0_I4B, "p=0, q=3, r=3: 0")
  n = GetCellDOF_Hexahedron(p=0_I4B, q=0_I4B, r=3_I4B)
  CALL OK(n .EQ. 0_I4B, "p=0, q=0, r=3: 0")
END BLOCK

END PROGRAM main
