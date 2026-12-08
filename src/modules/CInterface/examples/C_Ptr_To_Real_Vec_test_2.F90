!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: C_Ptr_To_Real_Vec does not free the memory of the caller
!
! The C pointer points to a Fortran array, which is not from malloc.
! The routine copies the values and leaves the array untouched.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LOC
USE CInterface, ONLY: C_Ptr_To_Real_Vec
USE GlobalData, ONLY: DFP
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), TARGET :: x(3)
REAL(DFP) :: vec(3)

x = [1.5_DFP, -2.5_DFP, 3.5_DFP]

! Test 1: copy from a Fortran array
BLOCK
  vec = 0.0_DFP
  CALL C_Ptr_To_Real_Vec(vec, C_LOC(x))
  CALL OK(ALL(vec .EQ. [1.5_DFP, -2.5_DFP, 3.5_DFP]), &
          "C_Ptr_To_Real_Vec: copy from C_LOC of array")
END BLOCK

! Test 2: the source is still valid, a second copy works
BLOCK
  vec = 0.0_DFP
  CALL C_Ptr_To_Real_Vec(vec, C_LOC(x))
  CALL OK(ALL(vec .EQ. x), "C_Ptr_To_Real_Vec: source kept")
END BLOCK

END PROGRAM main
