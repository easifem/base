!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strcat

PROGRAM main
USE CInterface, ONLY: C_Strcat
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_PTR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: src(3), dest(6)
TYPE(C_PTR) :: ans

! Test 1: append "cd" to "ab"
src = ["c", "d", C_NULL_CHAR]
dest = "x"
dest(1:3) = ["a", "b", C_NULL_CHAR]
ans = C_Strcat(C_LOC(dest), C_LOC(src))
CALL OK(ALL(dest .EQ. ["a", "b", "c", "d", C_NULL_CHAR, "x"]), &
        "C_Strcat: ab and cd")
CALL OK(C_ASSOCIATED(ans, C_LOC(dest)), "C_Strcat: returns dest")

! Test 2: append to an empty string
dest = "x"
dest(1) = C_NULL_CHAR
ans = C_Strcat(C_LOC(dest), C_LOC(src))
CALL OK(ALL(dest(1:3) .EQ. ["c", "d", C_NULL_CHAR]), &
        "C_Strcat: empty dest")

! Test 3: append an empty string
src(1) = C_NULL_CHAR
ans = C_Strcat(C_LOC(dest), C_LOC(src))
CALL OK(ALL(dest(1:3) .EQ. ["c", "d", C_NULL_CHAR]), &
        "C_Strcat: empty src")

END PROGRAM main
