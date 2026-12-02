!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strncpy for short and long sources

PROGRAM main
USE CInterface, ONLY: C_Strncpy
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: src(4), dest(6)
TYPE(C_PTR) :: ans

src = ["a", "b", "c", C_NULL_CHAR]

! Test 1: a short n copies n characters and no NUL character
dest = "x"
ans = C_Strncpy(C_LOC(dest), C_LOC(src), 2_C_SIZE_T)
CALL OK(ALL(dest .EQ. ["a", "b", "x", "x", "x", "x"]), &
        "C_Strncpy: n = 2")
CALL OK(C_ASSOCIATED(ans, C_LOC(dest)), "C_Strncpy: returns dest")

! Test 2: a long n fills the rest of the n characters with NUL
dest = "x"
ans = C_Strncpy(C_LOC(dest), C_LOC(src), 5_C_SIZE_T)
CALL OK(ALL(dest(1:3) .EQ. ["a", "b", "c"]), "C_Strncpy: n = 5, text")
CALL OK(ALL(dest(4:5) .EQ. C_NULL_CHAR), "C_Strncpy: n = 5, NUL")
CALL OK(dest(6) .EQ. "x", "C_Strncpy: n = 5, rest is unchanged")

! Test 3: n = 0 changes nothing
dest = "x"
ans = C_Strncpy(C_LOC(dest), C_LOC(src), 0_C_SIZE_T)
CALL OK(ALL(dest .EQ. "x"), "C_Strncpy: n = 0")

END PROGRAM main
