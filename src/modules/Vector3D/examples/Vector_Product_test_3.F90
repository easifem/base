!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Vector product of a Fortran vector and a Vector3D_
!
! The vector product is not symmetric: val .X. obj is -(obj .X. val).

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.X.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj, ans
REAL(DFP) :: val(3)

! Test 1: e1 .X. e2 is e3
BLOCK
  val = [1.0_DFP, 0.0_DFP, 0.0_DFP]
  obj = Vector3D([0.0_DFP, 1.0_DFP, 0.0_DFP])
  ans = val.X.obj
  CALL OK(ALL(ABS(ans%val - [0.0_DFP, 0.0_DFP, 1.0_DFP]) .LT. tol), &
          "e1 .X. e2 is e3")
END BLOCK

! Test 2: same result as two Vector3D_
BLOCK
  TYPE(Vector3D_) :: ans2

  val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  obj = Vector3D([1.0_DFP, 0.0_DFP, 3.0_DFP])
  ans = val.X.obj
  ans2 = Vector3D(val) .X.obj
  CALL OK(ALL(ABS(ans%val - ans2%val) .LT. tol), &
          "same as Vector3D(val) .X. obj")
END BLOCK

END PROGRAM main
