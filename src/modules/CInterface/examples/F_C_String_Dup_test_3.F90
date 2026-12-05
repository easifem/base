!> author: Vikas Sharma, Ph. D.
! date: 2026-12-05
! summary: F_C_String_Dup returns an empty C string for zero characters
!
! For an empty string, or a length of zero or less, the result is a
! valid C string of length 0, as from C strdup(""). It is not a null
! pointer, so C_Strlen can read it.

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

! Test 1: empty Fortran string
cptr = F_C_String_Dup("")
CALL OK(C_ASSOCIATED(cptr), "F_C_String_Dup: empty string is not null")
IF (C_ASSOCIATED(cptr)) THEN
  CALL OK(C_Strlen(cptr) .EQ. 0_C_SIZE_T, &
          "F_C_String_Dup: empty string has length 0")
  CALL OK(C_String_Value(cptr) .EQ. "", &
          "F_C_String_Dup: empty string text")
  CALL C_String_Free(cptr)
END IF

! Test 2: length = 0
cptr = F_C_String_Dup("abc", 0_I4B)
CALL OK(C_ASSOCIATED(cptr), "F_C_String_Dup: length = 0 is not null")
IF (C_ASSOCIATED(cptr)) THEN
  CALL OK(C_Strlen(cptr) .EQ. 0_C_SIZE_T, &
          "F_C_String_Dup: length = 0 gives length 0")
  CALL C_String_Free(cptr)
END IF

! Test 3: negative length
cptr = F_C_String_Dup("abc", -2_I4B)
CALL OK(C_ASSOCIATED(cptr), "F_C_String_Dup: length < 0 is not null")
IF (C_ASSOCIATED(cptr)) THEN
  CALL OK(C_Strlen(cptr) .EQ. 0_C_SIZE_T, &
          "F_C_String_Dup: length < 0 gives length 0")
  CALL C_String_Free(cptr)
END IF

END PROGRAM main
