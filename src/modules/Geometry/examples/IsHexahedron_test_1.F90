!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a hexahedron element with IsHexahedron
!
! Description:
!   IsHexahedron is true for hexahedron element types. The second form
!   checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Hexahedron27
USE GlobalData, ONLY: Prism6
USE ReferenceElement_Method, ONLY: IsHexahedron
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types
CALL OK(IsHexahedron(Hexahedron8), "Hexahedron8")
CALL OK(IsHexahedron(Hexahedron20), "Hexahedron20")
CALL OK(IsHexahedron(Hexahedron27), "Hexahedron27")
CALL OK(.NOT. IsHexahedron(Prism6), "Prism6 is not a hexahedron")

! Test 2: reference element
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=3)
  CALL OK(.NOT. IsHexahedron(obj), &
          "reference quadrangle is not a hexahedron")
END BLOCK

END PROGRAM main
