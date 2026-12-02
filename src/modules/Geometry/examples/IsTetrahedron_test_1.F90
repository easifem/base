!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a tetrahedron element with IsTetrahedron
!
! Description:
!   IsTetrahedron is true for tetrahedron element types. The second
!   form checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Tetrahedron4
USE GlobalData, ONLY: Tetrahedron20
USE ReferenceElement_Method, ONLY: IsTetrahedron
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: element types
CALL OK(IsTetrahedron(Tetrahedron4), "Tetrahedron4")
CALL OK(IsTetrahedron(Tetrahedron20), "Tetrahedron20")
CALL OK(.NOT. IsTetrahedron(Hexahedron8), &
        "Hexahedron8 is not a tetrahedron")

! Test 2: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=3)
  CALL OK(.NOT. IsTetrahedron(obj), &
          "reference triangle is not a tetrahedron")
END BLOCK

END PROGRAM main
