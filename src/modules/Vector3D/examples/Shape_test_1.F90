!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Shape(obj) is [3]

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Shape
IMPLICIT NONE

TYPE(Vector3D_) :: obj

! Test 1: shape of the default vector
BLOCK
  CALL OK(ALL(Shape(obj) .EQ. [3]), "Shape is [3]")
END BLOCK

END PROGRAM main
