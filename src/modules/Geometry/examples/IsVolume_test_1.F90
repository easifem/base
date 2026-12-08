!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a 3D element with IsVolume
!
! Description:
!   IsVolume is true for tetrahedron, hexahedron, prism and pyramid
!   element types. The second form checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceTriangle_
USE GlobalData, ONLY: Hexahedron20
USE GlobalData, ONLY: Line2
USE GlobalData, ONLY: Prism6
USE GlobalData, ONLY: Pyramid13
USE GlobalData, ONLY: Tetrahedron10
USE GlobalData, ONLY: Triangle3
USE ReferenceElement_Method, ONLY: IsVolume
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: 3D element types
CALL OK(IsVolume(Tetrahedron10), "Tetrahedron10")
CALL OK(IsVolume(Hexahedron20), "Hexahedron20")
CALL OK(IsVolume(Prism6), "Prism6")
CALL OK(IsVolume(Pyramid13), "Pyramid13")

! Test 2: lower dimension element types
CALL OK(.NOT. IsVolume(Triangle3), "Triangle3 is not a volume")
CALL OK(.NOT. IsVolume(Line2), "Line2 is not a volume")

! Test 3: reference element
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL OK(.NOT. IsVolume(obj), "reference triangle is not a volume")
END BLOCK

END PROGRAM main
