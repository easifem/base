!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Dot product of a Vector3D_ and a Fortran vector

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: DOT_PRODUCT
USE Vector3D_Method, ONLY: OPERATOR(.DOT.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj
REAL(DFP) :: val(4)

obj = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
val = [4.0_DFP, 5.0_DFP, 6.0_DFP, 100.0_DFP]

! Test 1: three values
BLOCK
  CALL OK(ABS(DOT_PRODUCT(obj, val(1:3)) - 32.0_DFP) .LT. tol, &
          "DOT_PRODUCT: three values")
  CALL OK(ABS((obj.DOT.val(1:3)) - 32.0_DFP) .LT. tol, &
          ".DOT.: three values")
END BLOCK

! Test 2: the missing components of val are 0
BLOCK
  CALL OK(ABS(DOT_PRODUCT(obj, val(1:2)) - 14.0_DFP) .LT. tol, &
          "two values")
  CALL OK(ABS(DOT_PRODUCT(obj=obj, val=val(1:1)) - 4.0_DFP) .LT. tol, &
          "one value")
END BLOCK

! Test 3: only the first three values are used
BLOCK
  CALL OK(ABS(DOT_PRODUCT(obj, val) - 32.0_DFP) .LT. tol, "four values")
END BLOCK

END PROGRAM main
