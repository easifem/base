!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: React (MDX) text of a reference element with ReactEncode
!
! Description:
!   ReactEncode returns the text of a reference element for a React
!   (MDX) page as a String. Each group of topologies is in a tab.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE ReferenceElement_Method, ONLY: ReactEncode
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTriangle_) :: obj
TYPE(String) :: astr

obj = ReferenceTriangle(nsd=2)
astr = ReactEncode(obj)

! Test 1: the text holds the name and the topology tabs
CALL OK(INDEX(astr%chars(), "Triangle3") .GT. 0, "name")
CALL OK(INDEX(astr%chars(), "PointTopology") .GT. 0, "point tab")
CALL OK(INDEX(astr%chars(), "EdgeTopology") .GT. 0, "edge tab")
CALL OK(INDEX(astr%chars(), "FacetTopology") .GT. 0, "facet tab")

END PROGRAM main
