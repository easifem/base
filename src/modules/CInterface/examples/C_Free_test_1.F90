!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Free for allocated memory and a null pointer

PROGRAM main
USE CInterface, ONLY: C_Free
USE CInterface, ONLY: C_Malloc
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr

! Test 1: free allocated memory. C_Free does not change the value of the
! pointer, so set it to null afterwards.
cptr = C_Malloc(16_C_SIZE_T)
CALL OK(C_ASSOCIATED(cptr), "C_Free: memory is allocated")
CALL C_Free(cptr)
cptr = C_NULL_PTR

! Test 2: freeing a null pointer does nothing
CALL C_Free(cptr)
CALL OK(.NOT. C_ASSOCIATED(cptr), "C_Free: null pointer")

END PROGRAM main
