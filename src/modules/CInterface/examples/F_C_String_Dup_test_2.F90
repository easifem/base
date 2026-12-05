!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: F_C_String_Dup with length larger than the Fortran string
!
! A length above LEN(F_string) is reduced to LEN(F_string). The
! routine copies only the text of F_string and reads nothing past it.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_ASSOCIATED
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_PTR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_SIZE_T
USE CInterface, ONLY: C_Strlen
USE CInterface, ONLY: C_String_Free
USE CInterface, ONLY: C_String_Value
USE CInterface, ONLY: F_C_String_Dup
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(C_PTR) :: cptr

! Test 1: length 100 for a string of length 3
cptr = F_C_String_Dup("abc", 100_I4B)
CALL OK(C_ASSOCIATED(cptr), "F_C_String_Dup: allocated")
CALL OK(C_Strlen(cptr) .EQ. 3_C_SIZE_T, &
        "F_C_String_Dup: length is LEN(F_string)")
CALL OK(C_String_Value(cptr) .EQ. "abc", "F_C_String_Dup: text")
CALL C_String_Free(cptr)

! Test 2: length equal to LEN(F_string)
cptr = F_C_String_Dup("abc", 3_I4B)
CALL OK(C_String_Value(cptr) .EQ. "abc", &
        "F_C_String_Dup: length = LEN(F_string)")
CALL C_String_Free(cptr)

END PROGRAM main
