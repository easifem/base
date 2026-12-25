!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: ContainsPoint for a line, a triangle and a quadrangle in 3D
!
! Description:
!   The elements have nsd = 3 and lie in the plane z = 0. A point must also
!   be in this plane. The vertex coordinates have fewer than 3 rows, so
!   the missing coordinates are zero.

PROGRAM main
USE BaseType, ONLY: ReferenceLine_
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: ContainsPoint
USE ReferenceLine_Method, ONLY: RefCoord_Line
USE ReferenceLine_Method, ONLY: ReferenceLine
USE ReferenceQuadrangle_Method, ONLY: RefCoord_Quadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE ReferenceTriangle_Method, ONLY: RefCoord_Triangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: above(3) = [0.0_DFP, 0.0_DFP, 0.1_DFP]

! Test 1: line from 0 to 1
BLOCK
  REAL(DFP), PARAMETER :: x(3) = [0.25_DFP, 0.0_DFP, 0.0_DFP]
  TYPE(ReferenceLine_) :: obj
  REAL(DFP) :: xij(1, 2)
  obj = ReferenceLine(nsd=3)
  xij = RefCoord_Line("UNIT")
  CALL OK(ContainsPoint(obj, xij, x), "line: inside")
  CALL OK(.NOT. ContainsPoint(obj, xij, x + above), "line: above")
END BLOCK

! Test 2: unit triangle
BLOCK
  REAL(DFP), PARAMETER :: x(3) = [0.25_DFP, 0.25_DFP, 0.0_DFP]
  TYPE(ReferenceTriangle_) :: obj
  REAL(DFP) :: xij(2, 3)
  obj = ReferenceTriangle(nsd=3)
  xij = RefCoord_Triangle("UNIT")
  CALL OK(ContainsPoint(obj, xij, x), "triangle: inside")
  CALL OK(.NOT. ContainsPoint(obj, xij, x + above), "triangle: above")
END BLOCK

! Test 3: unit quadrangle
BLOCK
  REAL(DFP), PARAMETER :: x(3) = [0.25_DFP, 0.75_DFP, 0.0_DFP]
  TYPE(ReferenceQuadrangle_) :: obj
  REAL(DFP) :: xij(2, 4)
  obj = ReferenceQuadrangle(nsd=3)
  xij = RefCoord_Quadrangle("UNIT")
  CALL OK(ContainsPoint(obj, xij, x), "quadrangle: inside")
  CALL OK(.NOT. ContainsPoint(obj, xij, x + above), "quadrangle: above")
END BLOCK

END PROGRAM main
