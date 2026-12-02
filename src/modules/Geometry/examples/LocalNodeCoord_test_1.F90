!> author: Vikas Sharma, Ph. D.
! date: 2026-11-27
! summary: Node coordinates of a reference element with LocalNodeCoord
!
! Description:
!   LocalNodeCoord returns a copy of refelem%xij, one node per column.
!   If xij is not allocated, the result has shape (0, 0).

PROGRAM main
USE BaseType, ONLY: ReferenceElement_
USE BaseType, ONLY: ReferenceQuadrangle_
USE GlobalData, ONLY: DFP
USE ReferenceElement_Method, ONLY: LocalNodeCoord
USE ReferenceQuadrangle_Method, ONLY: ReferenceQuadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

! Test 1: biunit quadrangle
BLOCK
  TYPE(ReferenceQuadrangle_) :: obj
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  obj = ReferenceQuadrangle(nsd=2, domainName="BIUNIT")
  xij = LocalNodeCoord(obj)
  CALL OK(ALL(SHAPE(xij) .EQ. SHAPE(obj%xij)), "shape")
  CALL OK(MAXVAL(ABS(xij - obj%xij)) .LT. 1.0E-12_DFP, "values")
END BLOCK

! Test 2: an empty reference element
BLOCK
  TYPE(ReferenceElement_) :: obj
  REAL(DFP), ALLOCATABLE :: xij(:, :)
  xij = LocalNodeCoord(obj)
  CALL OK(ALL(SHAPE(xij) .EQ. [0, 0]), "empty element: shape (0, 0)")
END BLOCK

END PROGRAM main
