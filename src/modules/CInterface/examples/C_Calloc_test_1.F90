!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Calloc, the memory is zero

PROGRAM main
USE CInterface, ONLY: C_Calloc
USE CInterface, ONLY: C_Free
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_F_POINTER
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZEOF
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr
INTEGER(I4B), POINTER :: vec(:)
INTEGER(I4B) :: anInt

! Test 1: the memory is allocated and all bytes are zero
cptr = C_Calloc(10_C_SIZE_T, C_SIZEOF(anInt))
CALL OK(C_ASSOCIATED(cptr), "C_Calloc: allocated")

CALL C_F_POINTER(cptr, vec, [10])
CALL OK(ALL(vec .EQ. 0_I4B), "C_Calloc: memory is zero")

! Test 2: the memory can be written and read
vec = 3_I4B
CALL OK(SUM(vec) .EQ. 30_I4B, "C_Calloc: write and read")

CALL C_Free(cptr)
END PROGRAM main
