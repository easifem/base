!> author: Vikas Sharma, Ph. D.
! date: 2026-11-26
! summary: Testing C2F_String

PROGRAM main
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE System_Utility, ONLY: C2F_String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(len=1, kind=C_CHAR), TARGET :: array(5000)
CHARACTER(:), ALLOCATABLE :: string

array = "x"

! Test 1: the result ends before the null character
array(1:4) = ["a", "b", " ", C_NULL_CHAR]
string = C2F_String(C_LOC(array))
CALL OK(string .EQ. "ab" .AND. LEN(string) .EQ. 3, "C2F_String: string")

! Test 2: an empty C string
array(1) = C_NULL_CHAR
string = C2F_String(C_LOC(array))
CALL OK(LEN(string) .EQ. 0, "C2F_String: empty string")

! Test 3: a null pointer gives the null character
string = C2F_String(C_NULL_PTR)
CALL OK(string .EQ. CHAR(0), "C2F_String: null pointer")

! Test 4: a C string with 4500 characters
array = "x"
array(4501) = C_NULL_CHAR
string = C2F_String(C_LOC(array))
CALL OK(LEN(string) .EQ. 4500, "C2F_String: long string")
END PROGRAM main
