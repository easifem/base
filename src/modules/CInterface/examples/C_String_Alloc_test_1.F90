!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_String_Alloc

PROGRAM main
USE CInterface, ONLY: C_Strlen
USE CInterface, ONLY: C_String_Alloc
USE CInterface, ONLY: C_String_Free
USE CInterface, ONLY: C_String_Value
USE CInterface, ONLY: F_C_String
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr

! Test 1: the new string is empty
cptr = C_String_Alloc(5_C_SIZE_T)
CALL OK(C_ASSOCIATED(cptr), "C_String_Alloc: allocated")
CALL OK(C_Strlen(cptr) .EQ. 0_C_SIZE_T, "C_String_Alloc: empty string")

! Test 2: the string has room for length characters and the NUL
CALL F_C_String("abcde", cptr)
CALL OK(C_String_Value(cptr) .EQ. "abcde", "C_String_Alloc: abcde")
CALL C_String_Free(cptr)

! Test 3: length zero has room for the NUL character
cptr = C_String_Alloc(0_C_SIZE_T)
CALL OK(C_Strlen(cptr) .EQ. 0_C_SIZE_T, "C_String_Alloc: length zero")
CALL C_String_Free(cptr)

END PROGRAM main
