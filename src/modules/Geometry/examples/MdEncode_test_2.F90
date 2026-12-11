!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Markdown text of an empty reference element
!
! Description:
!   MdEncode writes "NOT ALLOCATED" for the node coordinates and the
!   topology of a reference element when they are not allocated.

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE ReferenceElement_Method, ONLY: MdEncode
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceElement_) :: obj
TYPE(String) :: astr

! Test 1: empty element
astr = MdEncode(obj)
CALL OK(INDEX(astr%chars(), "Nodal Coordinates") .GT. 0, "coordinates")
CALL OK(INDEX(astr%chars(), "Topology: NOT ALLOCATED") .GT. 0, &
        "no topology")

! Test 2: entity counts without a topology array
obj%entityCounts = [2, 1, 0, 0]
astr = MdEncode(obj)
CALL OK(INDEX(astr%chars(), "PointTopology") .EQ. 0, "no point topology")

END PROGRAM main
