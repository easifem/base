!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Volume3D_Hexahedron for a unit cube, a moved cube and
! a parallelepiped

PROGRAM main
USE GlobalData, ONLY: DFP
USE ReferenceHexahedron_Method, ONLY: Volume3D_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

! Test 1: volume of the unit cube is 1
BLOCK
  REAL(DFP) :: ans

  CALL Volume3D_Hexahedron(xij=RefCoord_Hexahedron("UNIT"), ans=ans)
  CALL OK(ABS(ans - 1.0_DFP) .LT. tol, "unit cube volume is 1")
END BLOCK

! Test 2: moving the cube does not change its volume
BLOCK
  REAL(DFP) :: xij(3, 8), ans

  xij = RefCoord_Hexahedron("UNIT")
  xij(1, :) = xij(1, :) + 1.0_DFP
  xij(2, :) = xij(2, :) - 2.0_DFP
  xij(3, :) = xij(3, :) + 3.0_DFP
  CALL Volume3D_Hexahedron(xij=xij, ans=ans)
  CALL OK(ABS(ans - 1.0_DFP) .LT. tol, "moved cube volume is 1")
END BLOCK

! Test 3: a sheared cube (x = x + z) keeps volume 1
BLOCK
  REAL(DFP) :: xij(3, 8), ans

  xij = RefCoord_Hexahedron("UNIT")
  xij(1, :) = xij(1, :) + xij(3, :)
  CALL Volume3D_Hexahedron(xij=xij, ans=ans)
  CALL OK(ABS(ans - 1.0_DFP) .LT. tol, "sheared cube volume is 1")
END BLOCK

END PROGRAM main
