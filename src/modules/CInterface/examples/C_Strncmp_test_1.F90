!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strncmp

PROGRAM main
USE CInterface, ONLY: C_Strncmp
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: s1(4), s2(4)

s1 = ["a", "b", "c", C_NULL_CHAR]
s2 = ["a", "b", "x", C_NULL_CHAR]

! Test 1: only the first n characters are compared
CALL OK(C_Strncmp(C_LOC(s1), C_LOC(s2), 2_C_SIZE_T) .EQ. 0, &
        "C_Strncmp: n = 2")
CALL OK(C_Strncmp(C_LOC(s1), C_LOC(s2), 3_C_SIZE_T) .LT. 0, &
        "C_Strncmp: n = 3, abc < abx")
CALL OK(C_Strncmp(C_LOC(s2), C_LOC(s1), 3_C_SIZE_T) .GT. 0, &
        "C_Strncmp: n = 3, abx > abc")

! Test 2: n = 0 gives zero
CALL OK(C_Strncmp(C_LOC(s1), C_LOC(s2), 0_C_SIZE_T) .EQ. 0, &
        "C_Strncmp: n = 0")

! Test 3: the comparison stops at the NUL character
CALL OK(C_Strncmp(C_LOC(s1), C_LOC(s1), 100_C_SIZE_T) .EQ. 0, &
        "C_Strncmp: n is larger than the string")

END PROGRAM main
