!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Node numbers of a reference element with GetConnectivity
!
! Description:
!   GetConnectivity returns the node numbers of the cell of a reference
!   element: the nptrs of its last topology entry.

PROGRAM main
USE BaseType, ONLY: ReferenceQuadrangle_
USE BaseType, ONLY: ReferenceTriangle_
USE ReferenceElement_Method, ONLY: GetConnectivity
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE ReferenceTriangle_Method, ONLY: ReferenceTriangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: linear triangle
BLOCK
  TYPE(ReferenceTriangle_) :: obj
  obj = ReferenceTriangle(nsd=2)
  CALL OK(ALL(GetConnectivity(obj) .EQ. [1, 2, 3]), "triangle")
END BLOCK

! Test 2: linear quadrangle
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  obj = ReferenceQuadrangle(nsd=2)
  CALL OK(ALL(GetConnectivity(obj) .EQ. [1, 2, 3, 4]), "quadrangle")
END BLOCK

END PROGRAM main
