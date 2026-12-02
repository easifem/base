!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strlen_Safe

PROGRAM main
USE CInterface, ONLY: C_Strlen_Safe
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(4)

! Test 1: a null pointer has length zero
CALL OK(C_Strlen_Safe(C_NULL_PTR) .EQ. 0_C_SIZE_T, &
        "C_Strlen_Safe: null pointer")

! Test 2: the NUL character is not counted
buf = ["a", "b", "c", C_NULL_CHAR]
CALL OK(C_Strlen_Safe(C_LOC(buf)) .EQ. 3_C_SIZE_T, &
        "C_Strlen_Safe: abc")

! Test 3: empty string
buf(1) = C_NULL_CHAR
CALL OK(C_Strlen_Safe(C_LOC(buf)) .EQ. 0_C_SIZE_T, &
        "C_Strlen_Safe: empty string")

END PROGRAM main
