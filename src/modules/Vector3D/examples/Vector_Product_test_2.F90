!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Vector product of a Vector3D_ and a Fortran vector

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.X.)
USE Vector3D_Method, ONLY: Vector3D
USE Vector3D_Method, ONLY: Vector_Product
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj, ans
REAL(DFP) :: val(4)

obj = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
val = [1.0_DFP, 0.0_DFP, 3.0_DFP, 100.0_DFP]

! Test 1: three values
BLOCK
  ans = Vector_Product(obj, val(1:3))
  CALL OK(ALL(ABS(ans%val - [6.0_DFP, 0.0_DFP, -2.0_DFP]) .LT. tol), &
          "Vector_Product: three values")
  ans = obj.X.val(1:3)
  CALL OK(ALL(ABS(ans%val - [6.0_DFP, 0.0_DFP, -2.0_DFP]) .LT. tol), &
          ".X.: three values")
END BLOCK

! Test 2: the missing components of val are 0
BLOCK
  ans = Vector_Product(obj=obj, val=val(1:1))
  CALL OK(ALL(ABS(ans%val - [0.0_DFP, 3.0_DFP, -2.0_DFP]) .LT. tol), &
          "one value")
END BLOCK

! Test 3: only the first three values are used
BLOCK
  ans = Vector_Product(obj, val)
  CALL OK(ALL(ABS(ans%val - [6.0_DFP, 0.0_DFP, -2.0_DFP]) .LT. tol), &
          "four values")
END BLOCK

END PROGRAM main
