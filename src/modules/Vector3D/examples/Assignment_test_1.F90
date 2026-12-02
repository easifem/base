!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Assign a Fortran vector or a Vector3D_ to a Vector3D_

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: ASSIGNMENT(=)
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj, obj2

! Test 1: from a Fortran vector
BLOCK
  obj = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "three values")
  obj = [4.0_DFP, 5.0_DFP]
  CALL OK(ALL(ABS(obj%val - [4.0_DFP, 5.0_DFP, 0.0_DFP]) .LT. tol), &
          "two values")
END BLOCK

! Test 2: from another Vector3D_
BLOCK
  obj = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  obj2 = obj
  CALL OK(ALL(ABS(obj2%val - obj%val) .LT. tol), "Vector3D_")
END BLOCK

END PROGRAM main
