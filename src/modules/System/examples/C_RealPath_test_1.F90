!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C_RealPath

PROGRAM main
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_INTPTR_T
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_PTR
USE System_Utility, ONLY: C2F_String
USE SystemInterface, ONLY: C_RealPath
USE SystemInterface, ONLY: System_Free
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr
CHARACTER(:), ALLOCATABLE :: path

! Test 1: removes the dots of a path
cptr = C_RealPath("/usr/./.."//C_NULL_CHAR)
CALL OK(C_ASSOCIATED(cptr), "C_RealPath: associated")
path = C2F_String(cptr)
CALL OK(path .EQ. "/", "C_RealPath: resolved path")

! the caller must free the memory of the result
CALL System_Free(TRANSFER(cptr, 0_C_INTPTR_T))

! Test 2: a path that does not exist
cptr = C_RealPath("/easifem_no_such_file"//C_NULL_CHAR)
CALL OK(.NOT. C_ASSOCIATED(cptr), "C_RealPath: no such file")
END PROGRAM main
