!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Check for a 2D element with IsSurface
!
! Description:
!   IsSurface is true for triangle and quadrangle element types. The
!   second form checks obj%name.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: Hexahedron8
USE GlobalData, ONLY: Line3
USE GlobalData, ONLY: Quadrangle9
USE GlobalData, ONLY: Triangle3
USE GlobalData, ONLY: Triangle6
USE ReferenceElement_Method, ONLY: IsSurface
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: 2D element types
CALL OK(IsSurface(Triangle3), "Triangle3")
CALL OK(IsSurface(Triangle6), "Triangle6")
CALL OK(IsSurface(Quadrangle9), "Quadrangle9")

! Test 2: other element types
CALL OK(.NOT. IsSurface(Line3), "Line3 is not a surface")
CALL OK(.NOT. IsSurface(Hexahedron8), "Hexahedron8 is not a surface")

! Test 3: reference element
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=2)
  CALL OK(IsSurface(obj), "reference quadrangle")
END BLOCK

END PROGRAM main
