!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_Strncat

PROGRAM main
USE CInterface, ONLY: C_Strncat
USE ISO_C_BINDING, ONLY: C_ASSOCIATED
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_PTR
USE ISO_C_BINDING, ONLY: C_SIZE_T
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: src(4), dest(8)
TYPE(C_PTR) :: ans

src = ["c", "d", "e", C_NULL_CHAR]

! Test 1: append the first two characters of "cde" and a NUL character
dest = "x"
dest(1:3) = ["a", "b", C_NULL_CHAR]
ans = C_Strncat(C_LOC(dest), C_LOC(src), 2_C_SIZE_T)
CALL OK(ALL(dest(1:6) .EQ. ["a", "b", "c", "d", C_NULL_CHAR, "x"]), &
        "C_Strncat: n = 2")
CALL OK(C_ASSOCIATED(ans, C_LOC(dest)), "C_Strncat: returns dest")

! Test 2: n larger than the length of src
dest = "x"
dest(1:3) = ["a", "b", C_NULL_CHAR]
ans = C_Strncat(C_LOC(dest), C_LOC(src), 10_C_SIZE_T)
CALL OK(ALL(dest(1:7) .EQ. ["a", "b", "c", "d", "e", C_NULL_CHAR, &
                            "x"]), "C_Strncat: n = 10")

! Test 3: n = 0 appends nothing
dest = "x"
dest(1:3) = ["a", "b", C_NULL_CHAR]
ans = C_Strncat(C_LOC(dest), C_LOC(src), 0_C_SIZE_T)
CALL OK(ALL(dest(1:4) .EQ. ["a", "b", C_NULL_CHAR, "x"]), &
        "C_Strncat: n = 0")

END PROGRAM main
