!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Vector3D_Pointer(val) and Vector3D_Pointer(obj)

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: Vector3D
USE Vector3D_Method, ONLY: Vector3D_Pointer
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP

! Test 1: from a Fortran vector
BLOCK
  CLASS(Vector3D_), POINTER :: ptr

  ptr => Vector3D_Pointer([1.0_DFP, 2.0_DFP])
  CALL OK(ASSOCIATED(ptr), "val: associated")
  CALL OK(ALL(ABS(ptr%val - [1.0_DFP, 2.0_DFP, 0.0_DFP]) .LT. tol), &
          "val: components")
  DEALLOCATE (ptr)
END BLOCK

! Test 2: from a Vector3D_, the new object is independent
BLOCK
  CLASS(Vector3D_), POINTER :: ptr
  TYPE(Vector3D_) :: obj

  obj = Vector3D([1.0_DFP, 2.0_DFP, 3.0_DFP])
  ptr => Vector3D_Pointer(obj)
  CALL OK(ALL(ABS(ptr%val - obj%val) .LT. tol), "obj: components")
  ptr%val = 0.0_DFP
  CALL OK(ALL(ABS(obj%val - [1.0_DFP, 2.0_DFP, 3.0_DFP]) .LT. tol), &
          "obj: source is not changed")
  DEALLOCATE (ptr)
END BLOCK

END PROGRAM main
