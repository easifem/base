!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: GetTotalDimension(obj) returns tDimension

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: GetTotalDimension
IMPLICIT NONE

TYPE(Vector3D_) :: obj

! Test 1: default value
BLOCK
  CALL OK(GetTotalDimension(obj) .EQ. 1, "default is 1")
END BLOCK

! Test 2: value of the component
BLOCK
  obj%tDimension = 2
  CALL OK(GetTotalDimension(obj) .EQ. 2, "component is 2")
END BLOCK

END PROGRAM main
