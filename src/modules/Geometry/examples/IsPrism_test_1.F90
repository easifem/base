!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a prism element with IsPrism
!
! Description:
!   IsPrism is true for Prism6, Prism15 and Prism18. The second form
!   checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Prism15
USE GlobalData, ONLY: Prism18
USE GlobalData, ONLY: Pyramid5
USE ReferenceElement_Method, ONLY: IsPrism
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types
CALL OK(IsPrism(Prism6), "Prism6")
CALL OK(IsPrism(Prism15), "Prism15")
CALL OK(IsPrism(Prism18), "Prism18")
CALL OK(.NOT. IsPrism(Pyramid5), "Pyramid5 is not a prism")

! Test 2: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=3)
  CALL OK(.NOT. IsPrism(obj), "reference triangle is not a prism")
END BLOCK

END PROGRAM main
