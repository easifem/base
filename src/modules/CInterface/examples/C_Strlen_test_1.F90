!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strlen

PROGRAM main
USE CInterface, ONLY: C_Strlen
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(5)

! Test 1: the NUL character is not counted
buf = ["a", "b", "c", C_NULL_CHAR, "x"]
CALL OK(C_Strlen(C_LOC(buf)) .EQ. 3_C_SIZE_T, "C_Strlen: abc")

! Test 2: blanks are counted
buf = ["a", " ", " ", " ", C_NULL_CHAR]
CALL OK(C_Strlen(C_LOC(buf)) .EQ. 4_C_SIZE_T, "C_Strlen: blanks")

! Test 3: empty string
buf(1) = C_NULL_CHAR
CALL OK(C_Strlen(C_LOC(buf)) .EQ. 0_C_SIZE_T, "C_Strlen: empty string")

END PROGRAM main
