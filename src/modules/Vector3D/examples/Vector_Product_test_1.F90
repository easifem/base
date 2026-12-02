!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Vector product of two Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.X.)
USE Vector3D_Method, ONLY: Vector3D
USE Vector3D_Method, ONLY: Vector_Product
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj1, obj2, ans

obj1 = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
obj2 = Vector3D([1.0_DFP, 0.0_DFP, 3.0_DFP])

! Test 1: function and operator
BLOCK
  ans = Vector_Product(obj1, obj2)
  CALL OK(ALL(ABS(ans%val - [6.0_DFP, 0.0_DFP, -2.0_DFP]) .LT. tol), &
          "Vector_Product")
  ans = obj1.X.obj2
  CALL OK(ALL(ABS(ans%val - [6.0_DFP, 0.0_DFP, -2.0_DFP]) .LT. tol), ".X.")
END BLOCK

! Test 2: a swap changes the sign, equal vectors give 0
BLOCK
  ans = Vector_Product(obj2, obj1)
  CALL OK(ALL(ABS(ans%val + [6.0_DFP, 0.0_DFP, -2.0_DFP]) .LT. tol), &
          "swap: sign")
  ans = Vector_Product(obj1, obj1)
  CALL OK(ALL(ABS(ans%val) .LT. tol), "equal vectors: 0")
END BLOCK

END PROGRAM main
