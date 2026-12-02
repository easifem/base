!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Memcmp for equal and different memory

PROGRAM main
USE CInterface, ONLY: C_Memcmp
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: s1(4), s2(4)

s1 = ["a", "b", "c", "d"]
s2 = ["a", "b", "x", "d"]

! Test 1: same memory
CALL OK(C_Memcmp(C_LOC(s1), C_LOC(s1), 4_C_SIZE_T) .EQ. 0, &
        "C_Memcmp: same memory")

! Test 2: the sign tells the order
CALL OK(C_Memcmp(C_LOC(s1), C_LOC(s2), 4_C_SIZE_T) .LT. 0, &
        "C_Memcmp: s1 < s2")
CALL OK(C_Memcmp(C_LOC(s2), C_LOC(s1), 4_C_SIZE_T) .GT. 0, &
        "C_Memcmp: s2 > s1")

! Test 3: only n bytes are compared
CALL OK(C_Memcmp(C_LOC(s1), C_LOC(s2), 2_C_SIZE_T) .EQ. 0, &
        "C_Memcmp: first two bytes")
CALL OK(C_Memcmp(C_LOC(s1), C_LOC(s2), 0_C_SIZE_T) .EQ. 0, &
        "C_Memcmp: n = 0")

! Test 4: the comparison does not stop at a NUL character
s1 = ["a", C_NULL_CHAR, "c", "d"]
s2 = ["a", C_NULL_CHAR, "x", "d"]
CALL OK(C_Memcmp(C_LOC(s1), C_LOC(s2), 4_C_SIZE_T) .LT. 0, &
        "C_Memcmp: bytes after NUL")

END PROGRAM main
