!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Initiate a Vector3D_ from a Fortran vector

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Initiate
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj

! Test 1: three values
BLOCK
  CALL Initiate(obj, [1.0_DFP, 2.0_DFP, 3.0_DFP])
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "three values")
END BLOCK

! Test 2: the missing components are 0
BLOCK
  CALL Initiate(obj, [4.0_DFP, 5.0_DFP])
  CALL OK(ALL(ABS(obj%val - [4.0_DFP, 5.0_DFP, 0.0_DFP]) .LT. tol), &
          "two values")
  CALL Initiate(obj, [6.0_DFP])
  CALL OK(ALL(ABS(obj%val - [6.0_DFP, 0.0_DFP, 0.0_DFP]) .LT. tol), &
          "one value")
END BLOCK

! Test 3: only the first three values are used
BLOCK
  CALL Initiate(obj=obj, val=[1.0_DFP, 2.0_DFP, 3.0_DFP, 4.0_DFP, 5.0_DFP])
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "five values")
END BLOCK

END PROGRAM main
