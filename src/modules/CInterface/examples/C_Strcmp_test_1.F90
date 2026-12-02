!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strcmp

PROGRAM main
USE CInterface, ONLY: C_Strcmp
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: s1(5), s2(5)

! Test 1: the characters after the NUL character are ignored
s1 = ["a", "b", "c", C_NULL_CHAR, "p"]
s2 = ["a", "b", "c", C_NULL_CHAR, "q"]
CALL OK(C_Strcmp(C_LOC(s1), C_LOC(s2)) .EQ. 0, "C_Strcmp: same text")

! Test 2: the sign tells the order
s2(3) = "x"
CALL OK(C_Strcmp(C_LOC(s1), C_LOC(s2)) .LT. 0, "C_Strcmp: abc < abx")
CALL OK(C_Strcmp(C_LOC(s2), C_LOC(s1)) .GT. 0, "C_Strcmp: abx > abc")

! Test 3: a prefix is smaller
s2 = ["a", "b", C_NULL_CHAR, C_NULL_CHAR, C_NULL_CHAR]
CALL OK(C_Strcmp(C_LOC(s2), C_LOC(s1)) .LT. 0, "C_Strcmp: ab < abc")

! Test 4: empty strings
s2 = C_NULL_CHAR
CALL OK(C_Strcmp(C_LOC(s2), C_LOC(s2)) .EQ. 0, "C_Strcmp: empty strings")

END PROGRAM main
