!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Ptr_To_Real_Vec for REAL(DFP)
!
! The routine does not release the memory of the C pointer, so the
! memory from C_Malloc is freed here with C_Free.

PROGRAM main
USE CInterface, ONLY: C_Free
USE CInterface, ONLY: C_Malloc
USE CInterface, ONLY: C_Ptr_To_Real_Vec
USE GlobalData, ONLY: DFP
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr
REAL(DFP), POINTER :: p(:)
REAL(DFP) :: vec(3)

! Test 1: copy three values
cptr = C_Malloc(3_C_SIZE_T * C_SIZEOF(vec(1)))
CALL C_F_POINTER(cptr, p, [3])
p = [1.5_DFP, -2.5_DFP, 3.5_DFP]
vec = 0.0_DFP
CALL C_Ptr_To_Real_Vec(vec, cptr)
CALL OK(ALL(vec .EQ. [1.5_DFP, -2.5_DFP, 3.5_DFP]), &
        "C_Ptr_To_Real_Vec: three values")
CALL C_Free(cptr)

! Test 2: a null pointer gives zeros
vec = 5.0_DFP
CALL C_Ptr_To_Real_Vec(vec, C_NULL_PTR)
CALL OK(ALL(vec .EQ. 0.0_DFP), "C_Ptr_To_Real_Vec: null pointer")

END PROGRAM main
