!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Total dimension after Initiate, COPY and assignment
!
! A copy of a Vector3D_ takes the total dimension of the source. A vector
! made from a Fortran vector has total dimension 1.

PROGRAM main
USE BaseType, ONLY: Vector3D_
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
USE Vector3D_Method, ONLY: ASSIGNMENT(=)
USE Vector3D_Method, ONLY: COPY
USE Vector3D_Method, ONLY: GetTotalDimension
USE Vector3D_Method, ONLY: Initiate
USE Vector3D_Method, ONLY: SetTotalDimension
USE Vector3D_Method, ONLY: Vector3D_Pointer
IMPLICIT NONE

TYPE(Vector3D_) :: obj1
REAL(DFP) :: val(3)

val = [1.0_DFP, 2.0_DFP, 3.0_DFP]
CALL Initiate(obj1, val)
CALL SetTotalDimension(obj1, 2)

! Test 1: copy of a Vector3D_
BLOCK
  TYPE(Vector3D_) :: obj2, obj3, obj4

  CALL Initiate(obj2, obj1)
  CALL OK(GetTotalDimension(obj2) .EQ. 2, "Initiate(obj, Anotherobj)")

  CALL COPY(obj3, obj1)
  CALL OK(GetTotalDimension(obj3) .EQ. 2, "COPY")

  obj4 = obj1
  CALL OK(GetTotalDimension(obj4) .EQ. 2, "obj = Anotherobj")
END BLOCK

! Test 2: pointer to a copy
BLOCK
  CLASS(Vector3D_), POINTER :: ptr

  ptr => Vector3D_Pointer(obj1)
  CALL OK(ptr%tDimension .EQ. 2, "Vector3D_Pointer(obj)")
  DEALLOCATE (ptr)
END BLOCK

! Test 3: a Fortran vector sets the total dimension to 1
BLOCK
  TYPE(Vector3D_) :: obj2

  CALL SetTotalDimension(obj2, 2)
  CALL Initiate(obj2, val)
  CALL OK(GetTotalDimension(obj2) .EQ. 1, "Initiate(obj, Val)")

  CALL SetTotalDimension(obj2, 2)
  obj2 = val
  CALL OK(GetTotalDimension(obj2) .EQ. 1, "obj = Val")
END BLOCK

END PROGRAM main
