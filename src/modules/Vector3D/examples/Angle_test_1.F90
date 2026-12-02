!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Angle(u, v) and u .ANGLE. v, angle in radians

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Angle
USE Vector3D_Method, ONLY: OPERATOR(.ANGLE.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(Vector3D_) :: u, v
REAL(DFP) :: pi

pi = ACOS(-1.0_DFP)
u = Vector3D([2.0_DFP, 0.0_DFP, 0.0_DFP])

! Test 1: 90 degrees, function and operator
BLOCK
  v = Vector3D([0.0_DFP, 3.0_DFP, 0.0_DFP])
  CALL OK(ABS(Angle(u, v) - 0.5_DFP * pi) .LT. tol, "Angle: 90 degrees")
  CALL OK(ABS((u.ANGLE.v) - 0.5_DFP * pi) .LT. tol, ".ANGLE.: 90 degrees")
END BLOCK

! Test 2: 45 and 135 degrees
BLOCK
  v = Vector3D([1.0_DFP, 1.0_DFP, 0.0_DFP])
  CALL OK(ABS(Angle(u, v) - 0.25_DFP * pi) .LT. tol, "45 degrees")
  v = Vector3D([-1.0_DFP, 1.0_DFP, 0.0_DFP])
  CALL OK(ABS(Angle(u, v) - 0.75_DFP * pi) .LT. tol, "135 degrees")
END BLOCK

! Test 3: 0 and 180 degrees along an axis
BLOCK
  v = Vector3D([5.0_DFP, 0.0_DFP, 0.0_DFP])
  CALL OK(ABS(Angle(u, v)) .LT. tol, "0 degrees")
  v = Vector3D([-5.0_DFP, 0.0_DFP, 0.0_DFP])
  CALL OK(ABS(Angle(u, v) - pi) .LT. tol, "180 degrees")
END BLOCK

END PROGRAM main
