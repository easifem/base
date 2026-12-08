!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing ASSIGNMENT(=) of a C pointer to a Fortran string

PROGRAM main
USE CInterface, ONLY: ASSIGNMENT(=)
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE ISO_C_BINDING, ONLY: C_NULL_PTR
USE ISO_C_BINDING, ONLY: C_PTR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(6)
CHARACTER(8) :: astr
TYPE(C_PTR) :: cptr

buf = C_NULL_CHAR
buf(1:5) = ["h", "e", "l", "l", "o"]

! Test 1: the text is copied and the rest is blank
cptr = C_LOC(buf)
astr = "xxxxxxxx"
astr = cptr
CALL OK(astr .EQ. "hello   ", "Assignment: hello")

! Test 2: a null pointer gives a blank string
cptr = C_NULL_PTR
astr = cptr
CALL OK(astr .EQ. "        ", "Assignment: null pointer")

END PROGRAM main
