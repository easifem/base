!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Size(obj, dims) is 3

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Size
IMPLICIT NONE

TYPE(Vector3D_) :: obj

! Test 1: without and with dims
BLOCK
  CALL OK(Size(obj) .EQ. 3, "Size without dims")
  CALL OK(Size(obj, dims=1) .EQ. 3, "Size with dims=1")
END BLOCK

END PROGRAM main
