!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a quadrangle element with IsQuadrangle
!
! Description:
!   IsQuadrangle is true for quadrangle element types. The second form
!   checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Quadrangle4
USE GlobalData, ONLY: Quadrangle8
USE GlobalData, ONLY: Quadrangle16
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: IsQuadrangle
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: quadrangle element types
CALL OK(IsQuadrangle(Quadrangle4), "Quadrangle4")
CALL OK(IsQuadrangle(Quadrangle8), "Quadrangle8")
CALL OK(IsQuadrangle(Quadrangle16), "Quadrangle16")

! Test 2: other element types
CALL OK(.NOT. IsQuadrangle(Triangle6), "Triangle6 is not a quadrangle")
CALL OK(.NOT. IsQuadrangle(Hexahedron8), "Hexahedron8 is not a quadrangle")

! Test 3: reference element
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=2)
  CALL OK(IsQuadrangle(obj), "reference quadrangle")
END BLOCK

END PROGRAM main
