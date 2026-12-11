!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Vector_Product(vec, obj) of a Fortran vector and a Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Vector3D
USE Vector3D_Method, ONLY: Vector_Product
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
REAL(DFP), PARAMETER :: expected(3) = [-3.0_DFP, 6.0_DFP, -3.0_DFP]
TYPE(Vector3D_) :: obj, ans
REAL(DFP) :: vec(3)

vec = [1.0_DFP, 2.0_DFP, 3.0_DFP]
obj = Vector3D([4.0_DFP, 5.0_DFP, 6.0_DFP])

! Test 1: [1, 2, 3] x [4, 5, 6]
BLOCK
  ans = Vector_Product(vec, obj)
  CALL OK(ALL(ABS(ans%val - expected) .LT. tol), "vec x obj")
END BLOCK

! Test 2: the keywords select the order of the product
BLOCK
  ans = Vector_Product(obj=obj, vec=vec)
  CALL OK(ALL(ABS(ans%val - expected) .LT. tol), "keywords vec and obj")

  ans = Vector_Product(obj=obj, val=vec)
  CALL OK(ALL(ABS(ans%val + expected) .LT. tol), "keywords obj and val")
END BLOCK

END PROGRAM main
