!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: UnitVector(obj), Hat(obj) and .HAT. obj

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Hat
USE Vector3D_Method, ONLY: Norm2
USE Vector3D_Method, ONLY: OPERATOR(.HAT.)
USE Vector3D_Method, ONLY: UnitVector
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj, ans
REAL(DFP) :: want(3)

obj = Vector3D([2.0_DFP, -3.0_DFP, 6.0_DFP])
want = [2.0_DFP, -3.0_DFP, 6.0_DFP] / 7.0_DFP

! Test 1: the three names give the same result
BLOCK
  ans = UnitVector(obj)
  CALL OK(ALL(ABS(ans%val - want) .LT. tol), "UnitVector")
  ans = Hat(obj)
  CALL OK(ALL(ABS(ans%val - want) .LT. tol), "Hat")
  ans = .HAT.obj
  CALL OK(ALL(ABS(ans%val - want) .LT. tol), ".HAT.")
END BLOCK

! Test 2: the length is 1 and obj is not changed
BLOCK
  ans = UnitVector(obj)
  CALL OK(ABS(Norm2(ans) - 1.0_DFP) .LT. tol, "length is 1")
  CALL OK(ABS(Norm2(obj) - 7.0_DFP) .LT. tol, "obj is not changed")
END BLOCK

END PROGRAM main
