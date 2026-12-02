!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Dot product of a Fortran vector and a Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: OPERATOR(.DOT.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj
REAL(DFP) :: val(3)

obj = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
val = [4.0_DFP, 5.0_DFP, 6.0_DFP]

! Test 1: operator with the Fortran vector on the left
BLOCK
  CALL OK(ABS((val.DOT.obj) - 32.0_DFP) .LT. tol, "three values")
  CALL OK(ABS((val(1:2) .DOT.obj) - 14.0_DFP) .LT. tol, "two values")
END BLOCK

! Test 2: the order of the operands does not matter
BLOCK
  CALL OK(ABS((val.DOT.obj) - (obj.DOT.val)) .LT. tol, "symmetric")
END BLOCK

END PROGRAM main
