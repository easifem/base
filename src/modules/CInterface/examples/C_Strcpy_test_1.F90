!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strcpy

PROGRAM main
USE CInterface, ONLY: C_Strcpy
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_PTR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: src(5), dest(5)
TYPE(C_PTR) :: ans

! Test 1: copy up to and including the NUL character
src = ["a", "b", "c", C_NULL_CHAR, "y"]
dest = "x"
ans = C_Strcpy(C_LOC(dest), C_LOC(src))
CALL OK(ALL(dest .EQ. ["a", "b", "c", C_NULL_CHAR, "x"]), &
        "C_Strcpy: abc")
CALL OK(C_ASSOCIATED(ans, C_LOC(dest)), "C_Strcpy: returns dest")

! Test 2: an empty string copies only the NUL character
src(1) = C_NULL_CHAR
dest = "x"
ans = C_Strcpy(C_LOC(dest), C_LOC(src))
CALL OK(ALL(dest .EQ. [C_NULL_CHAR, "x", "x", "x", "x"]), &
        "C_Strcpy: empty string")

END PROGRAM main
