!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing GetEdgeDOF_Hexahedron, number of hierarchical DOF on
! the edges of a hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetEdgeDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: four parallel edges, one order per edge
! An edge of order p has p - 1 DOF
BLOCK
  INTEGER(I4B) :: n

  n = GetEdgeDOF_Hexahedron(pe1=3_I4B, pe2=2_I4B, pe3=1_I4B, pe4=4_I4B)
  CALL OK(n .EQ. 6_I4B, "orders 3,2,1,4: 6 DOF")

  n = GetEdgeDOF_Hexahedron(pe1=1_I4B, pe2=1_I4B, pe3=1_I4B, pe4=1_I4B)
  CALL OK(n .EQ. 0_I4B, "order 1 edges: 0 DOF")
END BLOCK

! Test 2: all 12 edges, orders p, q, r along x, y, z
BLOCK
  INTEGER(I4B) :: n

  n = GetEdgeDOF_Hexahedron(p=2_I4B, q=3_I4B, r=4_I4B)
  CALL OK(n .EQ. 24_I4B, "p=2, q=3, r=4: 4*1 + 4*2 + 4*3 = 24")
END BLOCK

! Test 3: all 12 edges, one order
BLOCK
  INTEGER(I4B) :: n

  n = GetEdgeDOF_Hexahedron(p=3_I4B)
  CALL OK(n .EQ. 24_I4B, "p=3: 12 * 2 = 24")
END BLOCK

! Test 4: all 12 edges, one order per edge
BLOCK
  INTEGER(I4B) :: n

  n = GetEdgeDOF_Hexahedron(px1=2_I4B, px2=2_I4B, px3=2_I4B, px4=2_I4B, &
                            py1=3_I4B, py2=3_I4B, py3=3_I4B, py4=3_I4B, &
                            pz1=1_I4B, pz2=1_I4B, pz3=1_I4B, pz4=1_I4B)
  CALL OK(n .EQ. 12_I4B, "x order 2, y order 3, z order 1: 12")
END BLOCK

END PROGRAM main
