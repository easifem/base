!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Angle of parallel vectors that do not lie along an axis
!
! The rounded cosine can be a little larger than 1. The angle must still be
! a number. Near 0 and pi the angle has an error of about 1.0E-8.

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Angle
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-7_DFP
TYPE(Vector3D_) :: u, v
REAL(DFP) :: pi

pi = ACOS(-1.0_DFP)
u = Vector3D([1.0_DFP, 1.0_DFP, 1.0_DFP])

! Test 1: equal vectors (a NaN fails the comparison)
BLOCK
  CALL OK(ABS(Angle(u, u)) .LT. tol, "equal vectors: 0")
END BLOCK

! Test 2: opposite vectors
BLOCK
  v = Vector3D([-1.0_DFP, -1.0_DFP, -1.0_DFP])
  CALL OK(ABS(Angle(u, v) - pi) .LT. tol, "opposite vectors: pi")
END BLOCK

END PROGRAM main
