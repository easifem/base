!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Initiate a Vector3D_ from an empty Fortran vector
!
! An empty vector gives the zero vector.

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Initiate
USE Vector3D_Method, ONLY: OPERATOR(.DOT.)
USE Vector3D_Method, ONLY: Vector3D
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(Vector3D_) :: obj
REAL(DFP) :: val(5)
INTEGER(I4B) :: n

! val(2:n) is empty, and the memory around it is not zero
val = [7.0_DFP, 8.0_DFP, 9.0_DFP, 10.0_DFP, 11.0_DFP]
n = 1

! Test 1: Initiate
BLOCK
  obj%val = 5.0_DFP
  CALL Initiate(obj, val(2:n))
  CALL OK(ALL(ABS(obj%val) .LT. tol), "Initiate: empty vector")
END BLOCK

! Test 2: Vector3D
BLOCK
  obj = Vector3D(val(2:n))
  CALL OK(ALL(ABS(obj%val) .LT. tol), "Vector3D: empty vector")
END BLOCK

! Test 3: dot product with an empty vector
BLOCK
  obj = Vector3D([1.0_DFP, 1.0_DFP, 1.0_DFP])
  CALL OK(ABS(obj.DOT.val(2:n)) .LT. tol, ".DOT.: empty vector")
END BLOCK

END PROGRAM main
