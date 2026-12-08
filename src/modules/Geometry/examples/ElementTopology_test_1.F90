!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Topology of an element with ElementTopology and .topology.
!
! Description:
!   ElementTopology maps an element type of any order to its topology,
!   a member of TypeElemNameOpt (point, line, triangle, quadrangle,
!   tetrahedron, hexahedron, prism, pyramid). The operator .topology.
!   does the same. An unknown type gives 0.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE BaseType, ONLY: TypeElemNameOpt
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Line11
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Pyramid14
USE GlobalData, ONLY: Quadrangle25
USE GlobalData, ONLY: Tetrahedron20
USE GlobalData, ONLY: Triangle28
USE ReferenceElement_Method, ONLY: ElementTopology
USE ReferenceElement_Method, ONLY: OPERATOR(.topology.)
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types, also of high order
CALL OK(ElementTopology(Point1) .EQ. TypeElemNameOpt%point, "Point1")
CALL OK(ElementTopology(Line11) .EQ. TypeElemNameOpt%line, "Line11")
CALL OK(ElementTopology(Triangle28) .EQ. TypeElemNameOpt%triangle, &
        "Triangle28")
CALL OK(ElementTopology(Quadrangle25) .EQ. TypeElemNameOpt%quadrangle, &
        "Quadrangle25")
CALL OK(ElementTopology(Tetrahedron20) .EQ. TypeElemNameOpt%tetrahedron, &
        "Tetrahedron20")
CALL OK(ElementTopology(Hexahedron27) .EQ. TypeElemNameOpt%hexahedron, &
        "Hexahedron27")
CALL OK(ElementTopology(Prism18) .EQ. TypeElemNameOpt%prism, "Prism18")
CALL OK(ElementTopology(Pyramid14) .EQ. TypeElemNameOpt%pyramid, &
        "Pyramid14")
CALL OK(ElementTopology(-1_I4B) .EQ. 0, "unknown element")

! Test 2: operator .topology.
CALL OK((.topology.Triangle28) .EQ. TypeElemNameOpt%triangle, &
        ".topology. element type")

! Test 3: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL OK(ElementTopology(obj) .EQ. TypeElemNameOpt%triangle, &
          "reference triangle")
  CALL OK((.topology.obj) .EQ. TypeElemNameOpt%triangle, &
          ".topology. reference triangle")
END BLOCK

END PROGRAM main
