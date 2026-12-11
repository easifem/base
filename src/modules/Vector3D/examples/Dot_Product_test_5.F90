!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: DOT_PRODUCT(vec, obj) of a Fortran vector and a Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: DOT_PRODUCT
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj
REAL(DFP) :: vec(4)

obj = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
vec = [4.0_DFP, 5.0_DFP, 6.0_DFP, 100.0_DFP]

! Test 1: two, three and four entries
BLOCK
  CALL OK(ABS(DOT_PRODUCT(vec(1:2), obj) - 14.0_DFP) .LT. tol, &
          "two entries")
  CALL OK(ABS(DOT_PRODUCT(vec(1:3), obj) - 32.0_DFP) .LT. tol, &
          "three entries")
  CALL OK(ABS(DOT_PRODUCT(vec, obj) - 32.0_DFP) .LT. tol, "four entries")
END BLOCK

! Test 2: keyword arguments
BLOCK
  CALL OK(ABS(DOT_PRODUCT(obj=obj, vec=vec) - 32.0_DFP) .LT. tol, &
          "keywords vec and obj")
  CALL OK(ABS(DOT_PRODUCT(obj=obj, val=vec) - 32.0_DFP) .LT. tol, &
          "keywords obj and val")
END BLOCK

END PROGRAM main
