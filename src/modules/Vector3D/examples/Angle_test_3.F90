!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Angle of vectors that are parallel or almost parallel
!
! The angle must be accurate near 0 and pi. The cosine of 1.0E-9 is
! rounded to 1, so a formula that uses the cosine alone gives 0.

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Angle
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: small = 1.0E-9_DFP
TYPE(Vector3D_) :: u, v
REAL(DFP) :: pi

pi = ACOS(-1.0_DFP)

! Test 1: parallel vectors (a NaN fails the comparison)
BLOCK
  u = Vector3D([1.0_DFP, 1.0_DFP, 1.0_DFP])
  CALL OK(ABS(Angle(u, u)) .LT. 1.0E-14_DFP, "equal vectors: 0")
END BLOCK

! Test 2: angle close to 0
BLOCK
  u = Vector3D([1.0_DFP, 0.0_DFP, 0.0_DFP])
  v = Vector3D([1.0_DFP, small, 0.0_DFP])
  CALL OK(ABS(Angle(u, v) - small) .LT. 1.0E-14_DFP, "close to 0")
END BLOCK

! Test 3: angle close to pi
BLOCK
  u = Vector3D([1.0_DFP, 0.0_DFP, 0.0_DFP])
  v = Vector3D([-1.0_DFP, small, 0.0_DFP])
  CALL OK(ABS(Angle(u, v) - (pi - small)) .LT. 1.0E-14_DFP, "close to pi")
END BLOCK

END PROGRAM main
