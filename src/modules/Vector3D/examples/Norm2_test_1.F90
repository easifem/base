!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Norm2(obj) and .NORM. obj, length of a Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Norm2
USE Vector3D_Method, ONLY: OPERATOR(.NORM.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj

! Test 1: function and operator
BLOCK
  obj = Vector3D([2.0_DFP, -3.0_DFP, 6.0_DFP])
  CALL OK(ABS(Norm2(obj) - 7.0_DFP) .LT. tol, "Norm2")
  CALL OK(ABS((.NORM.obj) - 7.0_DFP) .LT. tol, ".NORM.")
END BLOCK

! Test 2: zero vector
BLOCK
  obj = Vector3D([0.0_DFP, 0.0_DFP, 0.0_DFP])
  CALL OK(ABS(Norm2(obj)) .LT. tol, "zero vector: 0")
END BLOCK

END PROGRAM main
