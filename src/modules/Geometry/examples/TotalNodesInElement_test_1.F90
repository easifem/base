!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Number of nodes of an element with TotalNodesInElement
!
! Description:
!   TotalNodesInElement(elemType) returns the number of nodes of an
!   element type. TotalNodesInElement(obj) returns the number of nodes
!   of a reference element (columns of obj%xij) or of a reference
!   topology (size of obj%nptrs). An unknown type gives 0.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Line4
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: OPERATOR(.NNE.)
USE ReferenceElement_Method, ONLY: TotalNodesInElement
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types of each topology
CALL OK(TotalNodesInElement(Point1) .EQ. 1, "Point1")
CALL OK(TotalNodesInElement(Line4) .EQ. 4, "Line4")
CALL OK(TotalNodesInElement(Triangle6) .EQ. 6, "Triangle6")
CALL OK(TotalNodesInElement(Quadrangle8) .EQ. 8, "Quadrangle8")
CALL OK(TotalNodesInElement(Tetrahedron10) .EQ. 10, "Tetrahedron10")
CALL OK(TotalNodesInElement(Hexahedron20) .EQ. 20, "Hexahedron20")
CALL OK(TotalNodesInElement(Prism15) .EQ. 15, "Prism15")
CALL OK(TotalNodesInElement(Pyramid13) .EQ. 13, "Pyramid13")

! Test 2: unknown element type
CALL OK(TotalNodesInElement(-1_I4B) .EQ. 0, "unknown element")

! Test 3: reference element; .NNE. gives the same
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  TYPE(ReferenceElement_) :: empty
  obj = ReferenceTriangle(nsd=2)
  CALL OK(TotalNodesInElement(obj) .EQ. 3, "reference triangle")
  CALL OK((.NNE.obj) .EQ. 3, ".NNE. reference triangle")
  CALL OK(TotalNodesInElement(empty) .EQ. 0, "empty reference element")
END BLOCK

END PROGRAM main
