!> author: Vikas Sharma, Ph.D.
! date: 2026-11-28
! summary: Testing GetFacetDOF_Hexahedron, number of hierarchical DOF on
! the faces of a hexahedron

PROGRAM main
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: GetFacetDOF_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: one face with orders p and q has (p - 1) * (q - 1) DOF
BLOCK
  CALL OK(GetFacetDOF_Hexahedron(p=3_I4B, q=4_I4B) .EQ. 6_I4B, &
          "one face, p=3, q=4: 6")
  CALL OK(GetFacetDOF_Hexahedron(p=1_I4B, q=1_I4B) .EQ. 0_I4B, &
          "one face, p=1, q=1: 0")
END BLOCK

! Test 2: six faces, one order
BLOCK
  CALL OK(GetFacetDOF_Hexahedron(p=3_I4B) .EQ. 24_I4B, "p=3: 6 * 4 = 24")
END BLOCK

! Test 3: six faces, orders p, q, r along x, y, z
BLOCK
  INTEGER(I4B) :: n

  n = GetFacetDOF_Hexahedron(p=2_I4B, q=3_I4B, r=4_I4B)
  CALL OK(n .EQ. 22_I4B, "p=2, q=3, r=4: 2 * (2 + 3 + 6) = 22")
END BLOCK

! Test 4: two orders for each pair of parallel faces
BLOCK
  INTEGER(I4B) :: n

  n = GetFacetDOF_Hexahedron(pxy1=2_I4B, pxy2=3_I4B, pxz1=3_I4B, &
                             pxz2=3_I4B, pyz1=2_I4B, pyz2=2_I4B)
  CALL OK(n .EQ. 14_I4B, "xy (2,3), xz (3,3), yz (2,2): 14")
END BLOCK

END PROGRAM main
