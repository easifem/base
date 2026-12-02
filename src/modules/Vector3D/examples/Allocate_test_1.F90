!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Allocate(obj, dims) sets the vector to zero

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: ALLOCATE
USE Vector3D_Method, ONLY: Initiate
USE Vector3D_Method, ONLY: SetTotalDimension
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj

! Test 1: the components are 0 and tDimension is 1
BLOCK
  CALL Initiate(obj, [1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL SetTotalDimension(obj, 2)
  CALL ALLOCATE (obj, dims=3)
  CALL OK(ALL(ABS(obj%val) .LT. tol), "val is 0")
  CALL OK(obj%tDimension .EQ. 1, "tDimension is 1")
END BLOCK

END PROGRAM main
