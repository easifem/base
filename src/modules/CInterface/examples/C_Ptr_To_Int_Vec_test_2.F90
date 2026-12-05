!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: C_Ptr_To_Int_Vec does not free the memory of the caller
!
! The C pointer points to a Fortran array, which is not from malloc.
! The routine copies the values and leaves the array untouched.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LOC
USE CInterface, ONLY: C_Ptr_To_Int_Vec
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), TARGET :: x(3)
INTEGER(I4B) :: vec(3)

x = [1_I4B, 2_I4B, 3_I4B]

! Test 1: copy from a Fortran array
BLOCK
  vec = 0_I4B
  CALL C_Ptr_To_Int_Vec(vec, C_LOC(x))
  CALL OK(ALL(vec .EQ. [1_I4B, 2_I4B, 3_I4B]), &
          "C_Ptr_To_Int_Vec: copy from C_LOC of array")
END BLOCK

! Test 2: the source is still valid, a second copy works
BLOCK
  vec = 0_I4B
  CALL C_Ptr_To_Int_Vec(vec, C_LOC(x))
  CALL OK(ALL(vec .EQ. x), "C_Ptr_To_Int_Vec: source kept")
END BLOCK

END PROGRAM main
