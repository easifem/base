!> author: Vikas Sharma, Ph. D.
! date: 2026-11-25
! summary: Testing C_F_String when the Fortran string has one extra place

PROGRAM main
USE CInterface, ONLY: C_F_String
USE ISO_C_BINDING, ONLY: C_CHAR
USE ISO_C_BINDING, ONLY: C_LOC
USE ISO_C_BINDING, ONLY: C_NULL_CHAR
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(1, KIND=C_CHAR), TARGET :: buf(10)

buf = C_NULL_CHAR
buf(1:3) = ["a", "b", "c"]

! Test 1: three characters in a string of length four
BLOCK
  CHARACTER(4) :: astr
  astr = "xxxx"
  CALL C_F_String(astr, C_LOC(buf))
  CALL OK(astr .EQ. "abc ", "C_F_String: pointer, last place is blank")

  astr = "xxxx"
  CALL C_F_String(buf, astr)
  CALL OK(astr .EQ. "abc ", "C_F_String: chars, last place is blank")
END BLOCK

! Test 2: an empty C string in a string of length one
BLOCK
  CHARACTER(1) :: astr
  buf(1) = C_NULL_CHAR
  astr = "x"
  CALL C_F_String(astr, C_LOC(buf))
  CALL OK(astr .EQ. " ", "C_F_String: pointer, length one")

  astr = "x"
  CALL C_F_String(buf, astr)
  CALL OK(astr .EQ. " ", "C_F_String: chars, length one")
END BLOCK

END PROGRAM main
