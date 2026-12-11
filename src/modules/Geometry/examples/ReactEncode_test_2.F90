!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: React (MDX) text of incomplete reference elements
!
! Description:
!   ReactEncode writes "NOT ALLOCATED" for arrays that are not
!   allocated. It finds the topology of each entity also when the
!   element has no points or no edges.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Point1
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: ReactEncode
USE ReferenceElement_Method, ONLY: ReferenceTopology
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: empty element
BLOCK
  TYPE(ReferenceElement_) :: obj
  TYPE(String) :: astr
  astr = ReactEncode(obj)
  CALL OK(INDEX(astr%chars(), "Topology: NOT ALLOCATED") .GT. 0, &
          "empty element")
END BLOCK

! Test 2: one edge and no points. The name of the element is not set,
! so Line2 comes from the topology.
BLOCK
  TYPE(ReferenceElement_) :: obj
  TYPE(String) :: astr
  ALLOCATE (obj%xiJ(2, 2), obj%topology(1))
  obj%xiJ = 0.0_DFP
  obj%topology(1) = ReferenceTopology(nptrs=[1, 2], name=Line2)
  obj%entityCounts = [0, 1, 0, 0]
  astr = ReactEncode(obj)
  CALL OK(INDEX(astr%chars(), "Line2") .GT. 0, "no points: edge")
END BLOCK

! Test 3: one point, one face and no edges
BLOCK
  TYPE(ReferenceElement_) :: obj
  TYPE(String) :: astr
  ALLOCATE (obj%xiJ(2, 3), obj%topology(2))
  obj%xiJ = 0.0_DFP
  obj%topology(1) = ReferenceTopology(nptrs=[1], name=Point1)
  obj%topology(2) = ReferenceTopology(nptrs=[1, 2, 3], name=Triangle3)
  obj%entityCounts = [1, 0, 1, 0]
  astr = ReactEncode(obj)
  CALL OK(INDEX(astr%chars(), "Triangle3") .GT. 0, "no edges: face")
END BLOCK

END PROGRAM main
