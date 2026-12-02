!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: SetTotalDimension(obj, tDimension) sets tDimension

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Initiate
USE Vector3D_Method, ONLY: SetTotalDimension
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj

! Test 1: only tDimension changes
BLOCK
  CALL Initiate(obj, [1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL SetTotalDimension(obj, tDimension=2)
  CALL OK(obj%tDimension .EQ. 2, "tDimension")
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "val is not changed")
END BLOCK

END PROGRAM main
