!> author: Vikas Sharma, Ph.D.
! date: 2026-12-25
! summary: ContainsPoint for a line, a quadrangle and a tetrahedron
!
! Description:
!   Uses the biunit reference elements, with one point inside and one
!   point outside each element.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: ReferenceTetrahedron_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: ContainsPoint
USE ReferenceLine_Method, ONLY: RefCoord_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE ReferenceQuadrangle_Method, ONLY: RefCoord_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE ReferenceTetrahedron_Method, ONLY: RefCoord_Tetrahedron
USE ReferenceTetrahedron_Method, ONLY: ReferenceTetrahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: line from -1 to 1
BLOCK
  TYPE(ReferenceLine_) :: obj
  REAL(DFP) :: xij(1, 2)
  obj = ReferenceLine(nsd=1)
  xij = RefCoord_Line("BIUNIT")
  CALL OK(ContainsPoint(obj, xij, [-0.5_DFP]), "line: inside")
  CALL OK(.NOT. ContainsPoint(obj, xij, [1.5_DFP]), "line: outside")
END BLOCK

! Test 2: quadrangle [-1, 1] x [-1, 1]
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  REAL(DFP) :: xij(2, 4)
  obj = ReferenceQuadrangle(nsd=2)
  xij = RefCoord_Quadrangle("BIUNIT")
  CALL OK(ContainsPoint(obj, xij, [-0.5_DFP, 0.9_DFP]), &
          "quadrangle: inside")
  CALL OK(.NOT. ContainsPoint(obj, xij, [-0.5_DFP, 1.1_DFP]), &
          "quadrangle: outside")
END BLOCK

! Test 3: tetrahedron, its inclined face is x + y + z = -1
BLOCK
  TYPE(ReferenceTetrahedron_) :: obj
  REAL(DFP) :: xij(3, 4)
  obj = ReferenceTetrahedron(nsd=3)
  xij = RefCoord_Tetrahedron("BIUNIT")
  CALL OK(ContainsPoint(obj, xij, [-0.5_DFP, -0.5_DFP, -0.5_DFP]), &
          "tetrahedron: inside")
  CALL OK(.NOT. ContainsPoint(obj, xij, [0.0_DFP, 0.0_DFP, 0.0_DFP]), &
          "tetrahedron: outside")
END BLOCK

END PROGRAM main
