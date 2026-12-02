!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Projection(u, v), length of the projection of u on v

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.PROJECTION.)
USE Vector3D_Method, ONLY: Projection
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: u, v

u = Vector3D([4.0_DFP, 2.0_DFP, 3.0_DFP])

! Test 1: function and operator
BLOCK
  v = Vector3D([2.0_DFP, 0.0_DFP, 0.0_DFP])
  CALL OK(ABS(Projection(u, v) - 4.0_DFP) .LT. tol, "Projection")
  CALL OK(ABS((u.PROJECTION.v) - 4.0_DFP) .LT. tol, ".PROJECTION.")
END BLOCK

! Test 2: the sign is negative for an opposite direction
BLOCK
  v = Vector3D([0.0_DFP, 0.0_DFP, -7.0_DFP])
  CALL OK(ABS(Projection(u, v) + 3.0_DFP) .LT. tol, "opposite: negative")
END BLOCK

! Test 3: orthogonal vectors give 0
BLOCK
  v = Vector3D([1.0_DFP, -2.0_DFP, 0.0_DFP])
  CALL OK(ABS(Projection(u, v)) .LT. tol, "orthogonal: 0")
END BLOCK

END PROGRAM main
