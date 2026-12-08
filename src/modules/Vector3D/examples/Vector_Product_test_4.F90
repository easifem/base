!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Vector triple product of three Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.X.)
USE Vector3D_Method, ONLY: Vector3D
USE Vector3D_Method, ONLY: Vector_Product
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: u, v, w, ans, ans2

u = Vector3D([1.0_DFP, 0.0_DFP, 0.0_DFP])
v = Vector3D([0.0_DFP, 1.0_DFP, 0.0_DFP])
w = Vector3D([1.0_DFP, 2.0_DFP, 1.0_DFP])

! Test 1: value of u x (v x w)
BLOCK
  ans = Vector_Product(u, v, w)
  CALL OK(ALL(ABS(ans%val - [0.0_DFP, 1.0_DFP, 0.0_DFP]) .LT. tol), &
          "u x (v x w)")
END BLOCK

! Test 2: same as two vector products
BLOCK
  u = Vector3D([1.0_DFP, -2.0_DFP, 3.0_DFP])
  v = Vector3D([4.0_DFP, 1.0_DFP, -1.0_DFP])
  ans = Vector_Product(u, v, w)
  ans2 = u.X. (v.X.w)
  CALL OK(ALL(ABS(ans%val - ans2%val) .LT. tol), &
          "same as u .X. (v .X. w)")
END BLOCK

END PROGRAM main
