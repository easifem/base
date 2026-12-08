!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_String_Value

PROGRAM main
USE CInterface, ONLY: C_String_Value
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(6)
CHARACTER(:), ALLOCATABLE :: astr
TYPE(C_PTR) :: cptr

cptr = C_LOC(buf)

! Test 1: the result has the length of the C string
buf = ["a", "b", "c", C_NULL_CHAR, "x", "x"]
astr = C_String_Value(cptr)
CALL OK(astr .EQ. "abc", "C_String_Value: abc")
CALL OK(LEN(astr) .EQ. 3, "C_String_Value: length")

! Test 2: trailing blanks are kept
buf = ["a", " ", " ", C_NULL_CHAR, "x", "x"]
astr = C_String_Value(cptr)
CALL OK(LEN(astr) .EQ. 3, "C_String_Value: blanks are kept")

! Test 3: empty string
buf(1) = C_NULL_CHAR
astr = C_String_Value(cptr)
CALL OK(LEN(astr) .EQ. 0, "C_String_Value: empty string")

! Test 4: a null pointer gives an empty string
astr = C_String_Value(C_NULL_PTR)
CALL OK(LEN(astr) .EQ. 0, "C_String_Value: null pointer")

END PROGRAM main
