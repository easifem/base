!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Markdown text of a reference element with MdEncode
!
! Description:
!   MdEncode returns a markdown table of a reference element or of a
!   reference topology as a String. The text holds the element name,
!   the entity counts, the node coordinates and each topology.

PROGRAM main
USE BaseType, ONLY: ReferenceTetrahedron_
USE BaseType, ONLY: ReferenceTopology_
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Line2
USE ReferenceElement_Method, ONLY: MdEncode
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE ReferenceTetrahedron_Method, ONLY: ReferenceTetrahedron
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  TYPE(String) :: astr
  obj = ReferenceTriangle(nsd=2)
  astr = MdEncode(obj)
  CALL OK(INDEX(astr%chars(), "Triangle3") .GT. 0, "element: name")
  CALL OK(INDEX(astr%chars(), "Nodal Coordinates") .GT. 0, &
          "element: coordinates")
  ! a triangle has one face and no 3D cell
  CALL OK(INDEX(astr%chars(), "FaceTopology( 1 )") .GT. 0, &
          "element: face topology")
  CALL OK(INDEX(astr%chars(), "CellTopology") .EQ. 0, &
          "element: no cell topology")
END BLOCK

! Test 2: a tetrahedron has a cell
BLOCK
  TYPE(ReferenceTetrahedron_) :: obj
  TYPE(String) :: astr
  obj = ReferenceTetrahedron(nsd=3)
  astr = MdEncode(obj)
  CALL OK(INDEX(astr%chars(), "CellTopology( 1 )") .GT. 0, &
          "tetrahedron: cell topology")
END BLOCK

! Test 3: reference topology
BLOCK
  TYPE(ReferenceTopology_) :: topo
  TYPE(String) :: astr
  topo = ReferenceTopology(nptrs=[1, 2], name=Line2)
  astr = MdEncode(topo)
  CALL OK(INDEX(astr%chars(), "Line2") .GT. 0, "topology: name")
  CALL OK(INDEX(astr%chars(), "Nptrs") .GT. 0, "topology: nptrs row")
END BLOCK

! Test 4: reference topology without nptrs
BLOCK
  TYPE(ReferenceTopology_) :: topo
  TYPE(String) :: astr
  astr = MdEncode(topo)
  CALL OK(INDEX(astr%chars(), "NOT ALLOCATED") .GT. 0, &
          "topology: no nptrs")
END BLOCK

END PROGRAM main
