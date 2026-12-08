!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Normal(u, v), part of u normal to v

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: DOT_PRODUCT
USE Vector3D_Method, ONLY: Normal
USE Vector3D_Method, ONLY: OPERATOR(.NORMAL.)
USE Vector3D_Method, ONLY: ProjectionVector
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-13_DFP
TYPE(Vector3D_) :: u, v, ans

u = Vector3D([4.0_DFP, 2.0_DFP, 3.0_DFP])
v = Vector3D([2.0_DFP, 0.0_DFP, 0.0_DFP])

! Test 1: function and operator
BLOCK
  ans = Normal(u, v)
  CALL OK(ALL(ABS(ans%val - [0.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "Normal")
  ans = u.NORMAL.v
  CALL OK(ALL(ABS(ans%val - [0.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          ".NORMAL.")
END BLOCK

! Test 2: normal to v, and u is the sum of the two parts
BLOCK
  TYPE(Vector3D_) :: p

  v = Vector3D([1.0_DFP, -3.0_DFP, 2.0_DFP])
  ans = Normal(u, v)
  p = ProjectionVector(u, v)
  CALL OK(ABS(DOT_PRODUCT(ans, v)) .LT. tol, "normal to v")
  CALL OK(ALL(ABS(ans%val + p%val - u%val) .LT. tol), "sum is u")
END BLOCK

END PROGRAM main
