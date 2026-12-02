!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing LagrangeInDOF_Hexahedron, number of Lagrange
! polynomials strictly inside a hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: LagrangeInDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: same order in all directions, (order - 1)**3
BLOCK
  CALL OK(LagrangeInDOF_Hexahedron(order=1_I4B) .EQ. 0_I4B, "order 1: 0")
  CALL OK(LagrangeInDOF_Hexahedron(order=2_I4B) .EQ. 1_I4B, "order 2: 1")
  CALL OK(LagrangeInDOF_Hexahedron(order=3_I4B) .EQ. 8_I4B, "order 3: 8")
END BLOCK

! Test 2: orders p, q, r give (p - 1) * (q - 1) * (r - 1)
BLOCK
  INTEGER(I4B) :: n

  n = LagrangeInDOF_Hexahedron(p=2_I4B, q=3_I4B, r=4_I4B)
  CALL OK(n .EQ. 6_I4B, "p=2, q=3, r=4: 6")
END BLOCK

! Test 3: order 0 must not give a negative count
BLOCK
  INTEGER(I4B) :: n

  n = LagrangeInDOF_Hexahedron(order=0_I4B)
  CALL OK(n .GE. 0_I4B, "order 0: count is not negative")
END BLOCK

END PROGRAM main
