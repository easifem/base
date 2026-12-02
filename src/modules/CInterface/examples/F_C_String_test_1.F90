!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing F_C_String for a character vector and a C pointer

PROGRAM main
USE CInterface, ONLY: F_C_String
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(8)

! Test 1: character vector, the text is followed by a NUL character
buf = "x"
CALL F_C_String("abc", buf)
CALL OK(ALL(buf(1:4) .EQ. ["a", "b", "c", C_NULL_CHAR]), &
        "F_C_String: chars")

! Test 2: character vector, the length includes the NUL character
buf = "x"
CALL F_C_String("abcdef", buf, 4)
CALL OK(ALL(buf(1:4) .EQ. ["a", "b", "c", C_NULL_CHAR]), &
        "F_C_String: chars, truncated")

! Test 3: character vector, a large length does not change the result
buf = "x"
CALL F_C_String("ab", buf, 8)
CALL OK(ALL(buf(1:3) .EQ. ["a", "b", C_NULL_CHAR]), &
        "F_C_String: chars, large length")

! Test 4: C pointer
buf = "x"
CALL F_C_String("abc", C_LOC(buf))
CALL OK(ALL(buf .EQ. ["a", "b", "c", C_NULL_CHAR, "x", "x", "x", "x"]), &
        "F_C_String: pointer")

! Test 5: C pointer, the length includes the NUL character
buf = "x"
CALL F_C_String("abcdef", C_LOC(buf), 4)
CALL OK(ALL(buf(1:5) .EQ. ["a", "b", "c", C_NULL_CHAR, "x"]), &
        "F_C_String: pointer, truncated")

! Test 6: C pointer, a length of one leaves room for the NUL only
buf = "x"
CALL F_C_String("abc", C_LOC(buf), 1)
CALL OK(ALL(buf(1:2) .EQ. [C_NULL_CHAR, "x"]), &
        "F_C_String: pointer, length one")

! Test 7: C pointer, a length of zero changes nothing
buf = "x"
CALL F_C_String("abc", C_LOC(buf), 0)
CALL OK(ALL(buf .EQ. "x"), "F_C_String: pointer, length zero")

! Test 8: an empty string and trailing blanks
buf = "x"
CALL F_C_String("", C_LOC(buf))
CALL OK(buf(1) .EQ. C_NULL_CHAR, "F_C_String: empty string")

buf = "x"
CALL F_C_String("a  ", C_LOC(buf))
CALL OK(ALL(buf(1:4) .EQ. ["a", " ", " ", C_NULL_CHAR]), &
        "F_C_String: trailing blanks are kept")

! Test 9: a null pointer does nothing
CALL F_C_String("abc", C_NULL_PTR)
CALL OK(.TRUE., "F_C_String: null pointer")

END PROGRAM main
