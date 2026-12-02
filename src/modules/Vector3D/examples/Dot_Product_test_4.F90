!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Box product of three Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: DOT_PRODUCT
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: u, v, w

u = Vector3D([1.0_DFP, 0.0_DFP, 0.0_DFP])
v = Vector3D([0.0_DFP, 1.0_DFP, 0.0_DFP])
w = Vector3D([1.0_DFP, 2.0_DFP, 4.0_DFP])

! Test 1: value and cyclic permutations
BLOCK
  CALL OK(ABS(DOT_PRODUCT(u, v, w) - 4.0_DFP) .LT. tol, "u . (v x w)")
  CALL OK(ABS(DOT_PRODUCT(v, w, u) - 4.0_DFP) .LT. tol, "v . (w x u)")
  CALL OK(ABS(DOT_PRODUCT(w, u, v) - 4.0_DFP) .LT. tol, "w . (u x v)")
END BLOCK

! Test 2: a swap changes the sign, equal vectors give 0
BLOCK
  CALL OK(ABS(DOT_PRODUCT(u, w, v) + 4.0_DFP) .LT. tol, "u . (w x v)")
  CALL OK(ABS(DOT_PRODUCT(u, w, w)) .LT. tol, "u . (w x w) is 0")
END BLOCK

END PROGRAM main
