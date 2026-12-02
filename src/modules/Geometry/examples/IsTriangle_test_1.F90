!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a triangle element with IsTriangle
!
! Description:
!   IsTriangle is true for triangle element types. The second form
!   checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle10
USE GlobalData, ONLY: Triangle15b
USE ReferenceElement_Method, ONLY: IsTriangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: triangle element types
CALL OK(IsTriangle(Triangle3), "Triangle3")
CALL OK(IsTriangle(Triangle10), "Triangle10")
CALL OK(IsTriangle(Triangle15b), "Triangle15b")

! Test 2: other element types
CALL OK(.NOT. IsTriangle(Quadrangle4), "Quadrangle4 is not a triangle")

! Test 3: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL OK(IsTriangle(obj), "reference triangle")
END BLOCK

END PROGRAM main
