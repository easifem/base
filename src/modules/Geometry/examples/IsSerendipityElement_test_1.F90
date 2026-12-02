!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a serendipity element with IsSerendipityElement
!
! Description:
!   IsSerendipityElement is true for the incomplete 2D elements
!   Triangle9, Triangle12, Triangle15b and Quadrangle8. The second form
!   checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle6
USE GlobalData, ONLY: Triangle9
USE GlobalData, ONLY: Triangle12
USE GlobalData, ONLY: Triangle15b
USE ReferenceElement_Method, ONLY: IsSerendipityElement
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: serendipity element types
CALL OK(IsSerendipityElement(Triangle9), "Triangle9")
CALL OK(IsSerendipityElement(Triangle12), "Triangle12")
CALL OK(IsSerendipityElement(Triangle15b), "Triangle15b")
CALL OK(IsSerendipityElement(Quadrangle8), "Quadrangle8")

! Test 2: complete Lagrange element types
CALL OK(.NOT. IsSerendipityElement(Triangle6), "Triangle6 is complete")
CALL OK(.NOT. IsSerendipityElement(Quadrangle9), "Quadrangle9 is complete")

! Test 3: reference element
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=2)
  CALL OK(.NOT. IsSerendipityElement(obj), &
          "reference Quadrangle4 is complete")
END BLOCK

END PROGRAM main
