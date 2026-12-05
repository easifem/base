!> author: Vikas Sharma, Ph. D.
! date: 2026-12-06
! summary: C2F_String reads long C strings and handles a null pointer
!
! Regression test for issue #881: text of 4096 characters or more gave
! an empty string.

PROGRAM main
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_LOC
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_CHAR
USE, INTRINSIC :: ISO_C_BINDING, ONLY: C_NULL_PTR
USE System_Utility, ONLY: C2F_String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=1, kind=C_CHAR), TARGET :: array(10001)
CHARACTER(:), ALLOCATABLE :: string

! Test 1: exactly 4096 characters
array = "y"
array(4097) = C_NULL_CHAR
string = C2F_String(C_LOC(array))
CALL OK(LEN(string) .EQ. 4096 .AND. string .EQ. REPEAT("y", 4096), &
        "C2F_String: 4096 characters")

! Test 2: 10000 characters, last one different
array = "z"
array(10000) = "e"
array(10001) = C_NULL_CHAR
string = C2F_String(C_LOC(array))
CALL OK(LEN(string) .EQ. 10000 .AND. string(10000:10000) .EQ. "e", &
        "C2F_String: 10000 characters")

! Test 3: a null pointer gives one null character of length 1
string = C2F_String(C_NULL_PTR)
CALL OK(LEN(string) .EQ. 1 .AND. string .EQ. C_NULL_CHAR, &
        "C2F_String: null pointer has length 1")
END PROGRAM main
