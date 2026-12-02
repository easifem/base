!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Dot product of two Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: DOT_PRODUCT
USE Vector3D_Method, ONLY: OPERATOR(.DOT.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj1, obj2

obj1 = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
obj2 = Vector3D([1.0_DFP, 0.0_DFP, 3.0_DFP])

! Test 1: function and operator
BLOCK
  CALL OK(ABS(DOT_PRODUCT(obj1, obj2) - 10.0_DFP) .LT. tol, "DOT_PRODUCT")
  CALL OK(ABS((obj1.DOT.obj2) - 10.0_DFP) .LT. tol, ".DOT.")
END BLOCK

! Test 2: orthogonal vectors
BLOCK
  obj2 = Vector3D([2.0_DFP, -1.0_DFP, 0.0_DFP])
  CALL OK(ABS(DOT_PRODUCT(obj1, obj2)) .LT. tol, "orthogonal: 0")
END BLOCK

END PROGRAM main
