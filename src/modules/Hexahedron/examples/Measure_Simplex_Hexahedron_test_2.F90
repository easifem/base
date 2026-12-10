!> author: Vikas Sharma, Ph. D.
! date: 2026-12-10
! summary: Testing Measure_Simplex_Hexahedron with a high-order element

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceHexahedron_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Equidistance
USE GlobalData, ONLY: I4B
USE ReferenceHexahedron_Method, ONLY: HighorderElement_Hexahedron
USE ReferenceHexahedron_Method, ONLY: Measure_Simplex_Hexahedron
USE ReferenceHexahedron_Method, ONLY: RefCoord_Hexahedron
USE ReferenceHexahedron_Method, ONLY: ReferenceHexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(ReferenceHexahedron_) :: ref
TYPE(ReferenceElement_) :: high
REAL(DFP) :: ans

ref = ReferenceHexahedron(nsd=3_I4B)
CALL HighorderElement_Hexahedron(refelem=ref, order=2_I4B, obj=high, &
                                 ipType=Equidistance)

! Test 1: the 27 nodes of the biunit hexahedron, volume 8
ans = Measure_Simplex_Hexahedron(refelem=high, xij=high%xij)
CALL OK(ABS(ans - 8.0_DFP) .LT. tol, "27 nodes: biunit volume is 8")

! Test 2: the 8 vertices of a 1 x 2 x 3 box, volume 6
BLOCK
  REAL(DFP) :: xij(3, 8)

  xij = RefCoord_Hexahedron("UNIT")
  xij(2, :) = 2.0_DFP * xij(2, :)
  xij(3, :) = 3.0_DFP * xij(3, :)
  ans = Measure_Simplex_Hexahedron(refelem=high, xij=xij)
  CALL OK(ABS(ans - 6.0_DFP) .LT. tol, "8 vertices: box volume is 6")
END BLOCK

END PROGRAM main
