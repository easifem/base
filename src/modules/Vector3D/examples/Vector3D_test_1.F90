!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Vector3D(val), function returning a Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj

! Test 1: one, three and four values
BLOCK
  obj = Vector3D([1.0_DFP])
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "one value")
  obj = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "three values")
  obj = Vector3D(val=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP])
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "four values")
END BLOCK

END PROGRAM main
