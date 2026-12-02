!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing LagrangeDOF_Hexahedron, number of Lagrange
! polynomials on a hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: LagrangeDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: same order in all directions, (order + 1)**3
BLOCK
  CALL OK(LagrangeDOF_Hexahedron(order=1_I4B) .EQ. 8_I4B, "order 1: 8")
  CALL OK(LagrangeDOF_Hexahedron(order=2_I4B) .EQ. 27_I4B, "order 2: 27")
END BLOCK

! Test 2: orders p, q, r give (p + 1) * (q + 1) * (r + 1)
BLOCK
  INTEGER(I4B) :: n

  n = LagrangeDOF_Hexahedron(p=1_I4B, q=2_I4B, r=3_I4B)
  CALL OK(n .EQ. 24_I4B, "p=1, q=2, r=3: 24")
END BLOCK

END PROGRAM main
