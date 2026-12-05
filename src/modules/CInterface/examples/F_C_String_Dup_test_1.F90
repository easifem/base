!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing F_C_String_Dup

PROGRAM main
USE CInterface, ONLY: C_Strlen
USE CInterface, ONLY: C_String_Free
USE CInterface, ONLY: C_String_Value
USE CInterface, ONLY: F_C_String_Dup
USE GlobalData, ONLY: I4B
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr

! Test 1: new C string with the text of the Fortran string. The caller
! frees it.
cptr = F_C_String_Dup("abc")
CALL OK(C_ASSOCIATED(cptr), "F_C_String_Dup: allocated")
CALL OK(C_Strlen(cptr) .EQ. 3_C_SIZE_T, "F_C_String_Dup: length")
CALL OK(C_String_Value(cptr) .EQ. "abc", "F_C_String_Dup: text")
CALL C_String_Free(cptr)

! Test 2: copy the first two characters
cptr = F_C_String_Dup("abc", 2_I4B)
CALL OK(C_String_Value(cptr) .EQ. "ab", "F_C_String_Dup: length = 2")
CALL C_String_Free(cptr)

! Test 3: trailing blanks are kept
cptr = F_C_String_Dup("ab  ")
CALL OK(C_Strlen(cptr) .EQ. 4_C_SIZE_T, "F_C_String_Dup: blanks")
CALL C_String_Free(cptr)

! Test 4: an empty string gives an empty C string
cptr = F_C_String_Dup("")
CALL OK(C_ASSOCIATED(cptr), "F_C_String_Dup: empty string")
CALL OK(C_Strlen(cptr) .EQ. 0_C_SIZE_T, "F_C_String_Dup: empty length")
CALL C_String_Free(cptr)

END PROGRAM main
