!> author: Vikas Sharma, Ph. D.
! date: 2026-11-28
! summary: Testing Measure_Simplex_Hexahedron, the volume of a hexahedron

PROGRAM main
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: Measure_Simplex_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ReferenceHexahedron_) :: ref

ref = ReferenceHexahedron(nsd=3_I4B)

! Test 1: volume of the biunit hexahedron is 8
BLOCK
  REAL(DFP) :: ans

  ans = Measure_Simplex_Hexahedron(refelem=ref, &
                                   xij=RefCoord_Hexahedron("BIUNIT"))
  CALL OK(ABS(ans - 8.0_DFP) .LT. tol, "biunit volume is 8")
END BLOCK

! Test 2: volume of a 1 x 2 x 3 box is 6
BLOCK
  REAL(DFP) :: xij(3, 8), ans

  xij = RefCoord_Hexahedron("UNIT")
  xij(2, :) = 2.0_DFP * xij(2, :)
  xij(3, :) = 3.0_DFP * xij(3, :)
  ans = Measure_Simplex_Hexahedron(refelem=ref, xij=xij)
  CALL OK(ABS(ans - 6.0_DFP) .LT. tol, "1 x 2 x 3 box volume is 6")
END BLOCK

END PROGRAM main
