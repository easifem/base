!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check if a point is inside an element with ContainsPoint
!
! Description:
!   ContainsPoint is true if the point x lies in the element with vertex
!   coordinates xij. Only triangles are supported; other elements stop
!   the program.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: ContainsPoint
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(ReferenceTriangle_) :: obj

obj = ReferenceTriangle(nsd=2)

! Test 1: a point inside the unit triangle
CALL OK(ContainsPoint(obj, obj%xij, [0.25_DFP, 0.25_DFP]), "inside")

! Test 2: a point outside the unit triangle
CALL OK(.NOT. ContainsPoint(obj, obj%xij, [0.75_DFP, 0.75_DFP]), &
        "outside")

! Test 3: a point outside, with a negative coordinate
CALL OK(.NOT. ContainsPoint(obj, obj%xij, [-0.1_DFP, 0.5_DFP]), &
        "outside, negative x")

END PROGRAM main
