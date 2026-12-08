!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_String_Free

PROGRAM main
USE CInterface, ONLY: C_String_Alloc
USE CInterface, ONLY: C_String_Free
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr

! Test 1: the memory is freed and the pointer becomes null
cptr = C_String_Alloc(5_C_SIZE_T)
CALL OK(C_ASSOCIATED(cptr), "C_String_Free: allocated before")
CALL C_String_Free(cptr)
CALL OK(.NOT. C_ASSOCIATED(cptr), "C_String_Free: null after")

! Test 2: a second call does nothing
CALL C_String_Free(cptr)
CALL OK(.NOT. C_ASSOCIATED(cptr), "C_String_Free: second call")

END PROGRAM main
