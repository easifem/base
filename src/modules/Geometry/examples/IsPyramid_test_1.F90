!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a pyramid element with IsPyramid
!
! Description:
!   IsPyramid is true for Pyramid5, Pyramid13 and Pyramid14. The second
!   form checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid5
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Pyramid14
USE ReferenceElement_Method, ONLY: IsPyramid
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types
CALL OK(IsPyramid(Pyramid5), "Pyramid5")
CALL OK(IsPyramid(Pyramid13), "Pyramid13")
CALL OK(IsPyramid(Pyramid14), "Pyramid14")
CALL OK(.NOT. IsPyramid(Prism6), "Prism6 is not a pyramid")

! Test 2: reference element
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=3)
  CALL OK(.NOT. IsPyramid(obj), "reference quadrangle is not a pyramid")
END BLOCK

END PROGRAM main
